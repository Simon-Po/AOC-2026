{-# LANGUAGE NoRebindableSyntax #-}
{-# OPTIONS_GHC -fno-warn-missing-import-lists #-}
{-# OPTIONS_GHC -w #-}
module PackageInfo_uniplate (
    name,
    version,
    synopsis,
    copyright,
    homepage,
  ) where

import Data.Version (Version(..))
import Prelude

name :: String
name = "uniplate"
version :: Version
version = Version [1,6,13] []

synopsis :: String
synopsis = "Help writing simple, concise and fast generic operations."
copyright :: String
copyright = "Neil Mitchell 2006-2020"
homepage :: String
homepage = "https://github.com/ndmitchell/uniplate#readme"
