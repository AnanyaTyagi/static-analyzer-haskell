{-# LANGUAGE NoRebindableSyntax #-}
{-# OPTIONS_GHC -fno-warn-missing-import-lists #-}
{-# OPTIONS_GHC -w #-}
module PackageInfo_static_analyzer_small_expr (
    name,
    version,
    synopsis,
    copyright,
    homepage,
  ) where

import Data.Version (Version(..))
import Prelude

name :: String
name = "static_analyzer_small_expr"
version :: Version
version = Version [0,1,0,0] []

synopsis :: String
synopsis = "Static analyzer for a small expression language"
copyright :: String
copyright = ""
homepage :: String
homepage = ""
