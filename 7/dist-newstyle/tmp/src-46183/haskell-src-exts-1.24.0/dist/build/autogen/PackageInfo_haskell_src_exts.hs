{-# LANGUAGE NoRebindableSyntax #-}
{-# OPTIONS_GHC -fno-warn-missing-import-lists #-}
{-# OPTIONS_GHC -w #-}
module PackageInfo_haskell_src_exts (
    name,
    version,
    synopsis,
    copyright,
    homepage,
  ) where

import Data.Version (Version(..))
import Prelude

name :: String
name = "haskell_src_exts"
version :: Version
version = Version [1,24,0] []

synopsis :: String
synopsis = "Manipulating Haskell source: abstract syntax, lexer, parser, and pretty-printer"
copyright :: String
copyright = ""
homepage :: String
homepage = "https://github.com/haskell-suite/haskell-src-exts"
