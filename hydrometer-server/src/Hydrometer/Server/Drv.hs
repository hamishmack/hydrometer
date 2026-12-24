-- | Just enough of a .drv file: its outputs, input derivations and system,
-- and separately its system and required system features.  The server runs
-- on the hydra host, so the derivations hydra is building are in its store.
module Hydrometer.Server.Drv
  ( DrvInfo (..)
  , readDrv
  , parseDrv
  , readDrvFeatures
  , drvFeatures
  , storePath
  ) where

import Control.Applicative ((<|>))
import Control.Exception (SomeException, evaluate, try)
import Data.Aeson qualified as A
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Data.Text.Encoding.Error qualified as T

data DrvInfo = DrvInfo
  { dOutputs  :: ![Text]
    -- ^ Output paths (empty for content-addressed outputs, whose paths are
    -- not known until they are built).
  , dInputs   :: ![Text]
    -- ^ Full store paths of the input derivations.
  , dSystem   :: !Text
  } deriving stock (Show, Eq)

-- | The full path of a store object given by its basename or full path.
storePath :: Text -> Text
storePath p = if "/" `T.isPrefixOf` p then p else "/nix/store/" <> p

readDrv :: Text -> IO (Maybe DrvInfo)
readDrv p = do
  r <- try (BS.readFile (T.unpack (storePath p))) :: IO (Either SomeException ByteString)
  pure (either (const Nothing) parseDrv r)

-- | The ATerm terms a .drv uses.
data Term = Str !Text | List [Term] | Tuple [Term]

-- | @Derive(outputs, inputDrvs, inputSrcs, system, builder, args, env)@,
-- or the same inside @DrvWithVersion("...", ...)@.
parseDrv :: ByteString -> Maybe DrvInfo
parseDrv bs0 = do
  rest <- BS.stripPrefix "Derive" bs0 <|> BS.stripPrefix "DrvWithVersion" bs0
  (t, _) <- term rest
  fields <- case t of
    Tuple [Str _version, a, b, c, d, e, f, g] -> Just [a, b, c, d, e, f, g]
    Tuple fs -> Just fs
    _ -> Nothing
  case fields of
    [List outputs, List inputDrvs, _srcs, Str system, _builder, _args, List _env] ->
      Just DrvInfo
        { dOutputs = [ p | Tuple (Str _ : Str p : _) <- outputs, not (T.null p) ]
        , dInputs = [ p | Tuple (Str p : _) <- inputDrvs ]
        , dSystem = system }
    _ -> Nothing

-- | A derivation's system and requiredSystemFeatures, fully evaluated.
readDrvFeatures :: Text -> IO (Maybe (Text, [Text]))
readDrvFeatures p = do
  r <- try (BS.readFile (T.unpack (storePath p))) :: IO (Either SomeException ByteString)
  case either (const Nothing) drvFeatures r of
    Nothing -> pure Nothing
    Just (sys, fs) -> do
      -- Text is strict: forcing each one copies it out of the file's bytes,
      -- so a cached result does not keep the whole .drv alive.
      _ <- evaluate (T.length sys + sum (map T.length fs))
      pure (Just (sys, fs))

-- | The system and requiredSystemFeatures of a .drv, without parsing the
-- rest of it: 'parseDrv' builds every term, and a structured-attrs
-- derivation's @__json@ can be megabytes (haskell.nix plan derivations are
-- over 7 MB), so reading the features of every waiting step that way took
-- the server past its memory limit.  This skips the other terms in place,
-- and of @__json@ decodes only its top-level @requiredSystemFeatures@.
drvFeatures :: ByteString -> Maybe (Text, [Text])
drvFeatures bs0 = do
  r0 <- (BS.stripPrefix "Derive(" bs0)
    <|> (BS.stripPrefix "DrvWithVersion(" bs0 >>= skipTerm >>= comma)
  r1 <- skipTerm r0 >>= comma      -- outputs
  r2 <- skipTerm r1 >>= comma      -- input derivations
  r3 <- skipTerm r2 >>= comma      -- input sources
  (system, r4) <- rawString r3
  r5 <- comma r4 >>= skipTerm >>= comma >>= skipTerm >>= comma   -- builder, args
  env <- BS.stripPrefix "[" r5
  (json, plain) <- envValues Nothing Nothing env
  let features = case json of
        Just j -> fromMaybe [] (jsonTopField "requiredSystemFeatures" (unescape j) >>= A.decodeStrict)
        Nothing -> maybe [] (T.words . decode . unescape) plain
  pure (decode (unescape system), features)
  where
    comma = BS.stripPrefix ","
    -- The raw (still escaped) values of @__json@ and @requiredSystemFeatures@.
    envValues json plain r = case BC.uncons r of
      Just (']', _) -> Just (json, plain)
      Just ('(', r') -> do
        (k, a) <- rawString r'
        (v, b) <- comma a >>= rawString
        c <- BS.stripPrefix ")" b
        let json' = if k == "__json" then Just v else json
            plain' = if k == "requiredSystemFeatures" then Just v else plain
        case BC.uncons c of
          Just (',', d) -> envValues json' plain' d
          Just (']', _) -> Just (json', plain')
          _ -> Nothing
      _ -> Nothing
    decode = T.decodeUtf8With T.lenientDecode

-- | Skip one ATerm term without building it.
skipTerm :: ByteString -> Maybe ByteString
skipTerm s = case BC.uncons s of
  Just ('"', _) -> snd <$> rawString s
  Just ('[', r) -> items ']' r
  Just ('(', r) -> items ')' r
  _ -> Nothing
  where
    items close r = case BC.uncons r of
      Just (c, r') | c == close -> Just r'
      _ -> go r
      where
        go x = do
          x' <- skipTerm x
          case BC.uncons x' of
            Just (',', x'') -> go x''
            Just (c, x'') | c == close -> Just x''
            _ -> Nothing

-- | A quoted ATerm string as its raw bytes, escapes left in, and the rest.
rawString :: ByteString -> Maybe (ByteString, ByteString)
rawString s = do
  body <- BS.stripPrefix "\"" s
  end <- go body 0
  pure (BS.take end body, BS.drop (end + 1) body)
  where
    go b i = case BC.findIndex (\c -> c == '"' || c == '\\') (BS.drop i b) of
      Nothing -> Nothing
      Just j | BC.index b (i + j) == '"' -> Just (i + j)
             | otherwise -> go b (i + j + 2)

-- | Undo ATerm string escapes, in one allocation.
unescape :: ByteString -> ByteString
unescape s
  | BC.notElem '\\' s = s
  | otherwise = fst (BC.unfoldrN (BS.length s) step s)
  where
    step b = case BC.uncons b of
      Just ('\\', r) | Just (e, r') <- BC.uncons r -> Just (unescapeChar e, r')
      x -> x

unescapeChar :: Char -> Char
unescapeChar = \case 'n' -> '\n'; 'r' -> '\r'; 't' -> '\t'; c -> c

-- | The bytes of the value of a top-level field of a JSON object, found by
-- skipping the other values rather than parsing them.
jsonTopField :: ByteString -> ByteString -> Maybe ByteString
jsonTopField key j0 = BS.stripPrefix "{" (ws j0) >>= fields
  where
    fields r = case BC.uncons (ws r) of
      Just ('}', _) -> Nothing
      Just ('"', _) -> do
        (k, a) <- jsonString (ws r)
        b <- BS.stripPrefix ":" (ws a)
        let v = ws b
        rest <- skipJson v
        if k == key then Just (BS.take (BS.length v - BS.length rest) v) else
          case BC.uncons (ws rest) of
            Just (',', c) -> fields c
            _ -> Nothing
      _ -> Nothing
    ws = BC.dropWhile (`elem` (" \t\r\n" :: String))

-- | A JSON string's raw contents (escapes left in) and the rest.
jsonString :: ByteString -> Maybe (ByteString, ByteString)
jsonString = rawString

-- | Skip one JSON value.
skipJson :: ByteString -> Maybe ByteString
skipJson v = case BC.uncons v of
  Just ('"', _) -> snd <$> jsonString v
  Just (c, r) | c == '{' || c == '[' -> nested (1 :: Int) r
  Just _ -> Just (BC.dropWhile (`notElem` (",}] \t\r\n" :: String)) v)
  Nothing -> Nothing
  where
    nested 0 r = Just r
    nested d r = case BC.findIndex (`elem` ("\"{}[]" :: String)) r of
      Nothing -> Nothing
      Just i -> case BC.index r i of
        '"' -> snd <$> jsonString (BS.drop i r) >>= nested d
        c | c == '{' || c == '[' -> nested (d + 1) (BS.drop (i + 1) r)
          | otherwise -> nested (d - 1) (BS.drop (i + 1) r)

-- | Parse one term, returning the rest of the input.
term :: ByteString -> Maybe (Term, ByteString)
term s = case BC.uncons s of
  Just ('"', r) -> str r
  Just ('[', r) -> seqOf ']' List r
  Just ('(', r) -> seqOf ')' Tuple r
  _ -> Nothing
  where
    seqOf close mk r = case BC.uncons r of
      Just (c, r') | c == close -> Just (mk [], r')
      _ -> go [] r
      where
        go acc x = do
          (t, x') <- term x
          case BC.uncons x' of
            Just (',', x'') -> go (t : acc) x''
            Just (c, x'') | c == close -> Just (mk (reverse (t : acc)), x'')
            _ -> Nothing
    -- A string with @\\@ escapes for quote, backslash, n, r and t.
    str r = go [] r
      where
        go acc x =
          let (chunk, more) = BC.break (\c -> c == '"' || c == '\\') x
              acc' = chunk : acc
          in case BC.uncons more of
            Just ('"', after) -> Just (Str (decode (BS.concat (reverse acc'))), after)
            Just ('\\', esc) -> case BC.uncons esc of
              Just (e, after) -> go (BC.singleton (unescapeChar e) : acc') after
              Nothing -> Nothing
            _ -> Nothing
    decode = T.decodeUtf8With T.lenientDecode
