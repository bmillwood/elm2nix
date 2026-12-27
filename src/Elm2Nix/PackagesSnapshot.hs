{- Writes a binary serialized package registry for the Elm compiler to consume.

  Mirrors Elm upstream code from:
  - https://github.com/elm/compiler/blob/master/builder/src/Deps/Registry.hs
  - https://github.com/elm/compiler/blob/master/compiler/src/Elm/Package.hs
  - https://github.com/elm/compiler/blob/master/compiler/src/Elm/Version.hs
-}
{-# LANGUAGE OverloadedStrings #-}

module Elm2Nix.PackagesSnapshot
  ( snapshot,
  )
where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as Builder
import qualified Data.List as List
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Word (Word16)
import Elm2Nix.ElmJson (readElmJson, readElmVersion, toErrorMessage)

data Name
  = Name
  { _author :: !Text,
    _project :: !Text
  }
  deriving (Eq, Ord)

parseName :: (MonadFail m) => Text -> m Name
parseName n =
  case Text.splitOn "/" n of
    [author, package] -> pure $ Name author package
    lst -> fail $ "wrong package name: " <> show lst

data Version
  = Version
  { _major :: {-# UNPACK #-} !Word16,
    _minor :: {-# UNPACK #-} !Word16,
    _patch :: {-# UNPACK #-} !Word16
  }
  deriving (Eq, Ord)

parseVersion :: (MonadFail m) => Text -> m Version
parseVersion x =
  case Text.splitOn "." x of
    [major, minor, patch] ->
      return $
        Version
          (read (Text.unpack major))
          (read (Text.unpack minor))
          (read (Text.unpack patch))
    _ ->
      fail "failure parsing version"

data KnownVersions
  = KnownVersions
  { _newest :: Version,
    _previous :: ![Version]
  }

data Registry
  = Registry
  { _count :: !Int,
    _versions :: !(Map Name KnownVersions)
  }

-- | The registry.dat layout changed in Elm 0.19.3, when the compiler moved from
-- Data.Binary (big-endian, Int64 lengths) to its own little-endian encoding with
-- Word32 lengths. Compare @instance Binary Registry@ in Deps/Registry.hs of
-- elm/compiler 0.19.2 with @eRegistry@ in 0.19.3. Otherwise the layout is the
-- same: names are a length byte followed by UTF-8, and versions are three bytes,
-- or 255 followed by three Word16s.
data RegistryFormat
  = BinaryBigEndian
  | BytesLittleEndian

registryFormatFor :: Version -> RegistryFormat
registryFormatFor elmVersion
  | elmVersion >= Version 0 19 3 = BytesLittleEndian
  | otherwise = BinaryBigEndian

encodeRegistry :: RegistryFormat -> Registry -> Builder.Builder
encodeRegistry format (Registry count packages) =
  int count <> dict packages
  where
    (int, word16, len) =
      case format of
        BinaryBigEndian -> (Builder.int64BE . fromIntegral, Builder.word16BE, Builder.int64BE . fromIntegral)
        BytesLittleEndian -> (Builder.int64LE . fromIntegral, Builder.word16LE, Builder.word32LE . fromIntegral)

    -- Both formats rely on entries appearing in ascending order of name:
    -- the compiler builds its Map from them without checking.
    dict m = len (Map.size m) <> foldMap (\(k, v) -> name k <> knownVersions v) (Map.toAscList m)

    list xs = len (length xs) <> foldMap version xs

    string8 t =
      let bs = Text.encodeUtf8 t
       in Builder.word8 (fromIntegral (BS.length bs)) <> Builder.byteString bs

    name (Name author project) = string8 author <> string8 project

    knownVersions (KnownVersions newest previous) = version newest <> list previous

    version (Version major minor patch)
      | major < 255 && minor < 256 && patch < 256 =
          foldMap (Builder.word8 . fromIntegral) [major, minor, patch]
      | otherwise = Builder.word8 255 <> foldMap word16 [major, minor, patch]

snapshot :: FilePath -> Maybe String -> FilePath -> IO ()
snapshot elmJson elmVersionOverride writeTo = do
  deps <- either (error . toErrorMessage) id <$> readElmJson elmJson
  elmVersion <-
    case elmVersionOverride of
      Just v -> parseVersion (Text.pack v)
      Nothing -> either (error . toErrorMessage) parseVersion =<< readElmVersion elmJson
  let parseDep (k, v) = do
        name <- parseName (Text.pack k)
        version <- parseVersion (Text.pack v)
        pure (name, [version])
  packages <- toKnownVersions . Map.fromListWith (<>) <$> mapM parseDep deps
  let size = Map.foldr' addEntry 0 packages
      registry = Registry size packages

      addEntry :: KnownVersions -> Int -> Int
      addEntry (KnownVersions _ vs) count =
        count + 1 + length vs

  Builder.writeFile writeTo (encodeRegistry (registryFormatFor elmVersion) registry)

toKnownVersions :: Map.Map Name [Version] -> Map.Map Name KnownVersions
toKnownVersions =
  fmap
    ( \versions ->
        case List.sortBy (flip compare) versions of
          v : vs -> KnownVersions v vs
          [] -> undefined
    )
