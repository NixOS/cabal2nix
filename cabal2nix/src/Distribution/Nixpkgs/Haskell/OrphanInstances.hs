{-# OPTIONS_GHC -fno-warn-orphans #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE CPP #-}

module Distribution.Nixpkgs.Haskell.OrphanInstances ( ) where

import Control.DeepSeq
import Data.Maybe ( fromMaybe )
import Data.String
import qualified Data.Text as T
import Data.Yaml
import Distribution.Compiler
import Distribution.Nixpkgs.Meta
import Distribution.Package
import Distribution.Parsec
import Distribution.System
import Distribution.Types.PackageVersionConstraint
import Distribution.Pretty as Cabal
import qualified Data.Version as Base
import Distribution.Version
import Language.Nix.PrettyPrinting as Nix

instance NFData CompilerInfo
#if !MIN_VERSION_Cabal(3,18,0)
instance NFData AbiTag
#endif

-- IsString

instance IsString Version where
  fromString = text2isString parseVersion

instance IsString VersionRange where
  fromString = text2isString parseVersionRange

instance IsString PackageIdentifier where
  fromString = text2isString parsePackageIdentifier

instance IsString PackageVersionConstraint where
  fromString = text2isString parsePackageVersionConstraint

instance IsString CompilerId where
  fromString = text2isString parseCompilerId

-- FromJSON

instance FromJSON NixpkgsPlatform where
  parseJSON = parseJSONString ("NixpkgsPlatform", nixpkgsPlatformFromString)

instance FromJSON PackageName where
  parseJSON = parseJSONString ("PackageName", Just . mkPackageName)

instance FromJSON PackageIdentifier where
  parseJSON = parseJSONString parsePackageIdentifier

instance FromJSON VersionRange where
  parseJSON = parseJSONString parseVersionRange

instance FromJSON PackageVersionConstraint where
  parseJSON = parseJSONString parsePackageVersionConstraint

instance FromJSON CompilerInfo where
  parseJSON v = (\c -> unknownCompilerInfo c NoAbiTag) <$> parseJSONString parseCompilerId v

instance Nix.Pretty Version where
  pPrint = pretty

instance Nix.Pretty PackageName where
  pPrint = pretty

instance Nix.Pretty PackageIdentifier where
  pPrint = pretty

instance Nix.Pretty CompilerId where
  pPrint = pretty

instance Nix.Pretty Platform where
  pPrint = pretty

instance Nix.Pretty Base.Version where
  pPrint = text . Base.showVersion

-- Concrete 'StringParser's to be used in the instances

parseVersion :: StringParser Version
parseVersion = ("Version", simpleParsec)

parseVersionRange :: StringParser VersionRange
parseVersionRange = ("VersionRange", simpleParsec)

parsePackageIdentifier :: StringParser PackageIdentifier
parsePackageIdentifier = ("PackageIdentifier", simpleParsec)

parsePackageVersionConstraint :: StringParser PackageVersionConstraint
parsePackageVersionConstraint = ("PackageVersionConstraint", simpleParsec)

parseCompilerId :: StringParser CompilerId
parseCompilerId = ("CompilerId", simpleParsec)

-- parsing tools

-- | A parser for strings, paired with the name of the type it parses, which
--   is used in error messages.
type StringParser a = (String, String -> Maybe a)

text2isString :: StringParser a -> String -> a
text2isString (t, p) s = fromMaybe (error ("fromString: " ++ invalid t s)) (p s)

parseJSONString :: StringParser a -> Value -> Parser a
parseJSONString (t, p) = withText t $ \txt ->
  let s = T.unpack txt in maybe (fail ("parseJSON: " ++ invalid t s)) pure (p s)

invalid :: String -> String -> String
invalid t s = show s ++ " is not a valid " ++ t
