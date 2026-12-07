{-# LANGUAGE CPP #-}
{-# LANGUAGE NoRebindableSyntax #-}
#if __GLASGOW_HASKELL__ >= 810
{-# OPTIONS_GHC -Wno-prepositive-qualified-module #-}
#endif
{-# OPTIONS_GHC -fno-warn-missing-import-lists #-}
{-# OPTIONS_GHC -w #-}
module Paths_uniplate (
    version,
    getBinDir, getLibDir, getDynLibDir, getDataDir, getLibexecDir,
    getDataFileName, getSysconfDir
  ) where


import qualified Control.Exception as Exception
import qualified Data.List as List
import Data.Version (Version(..))
import System.Environment (getEnv)
import Prelude


#if defined(VERSION_base)

#if MIN_VERSION_base(4,0,0)
catchIO :: IO a -> (Exception.IOException -> IO a) -> IO a
#else
catchIO :: IO a -> (Exception.Exception -> IO a) -> IO a
#endif

#else
catchIO :: IO a -> (Exception.IOException -> IO a) -> IO a
#endif
catchIO = Exception.catch

version :: Version
version = Version [1,6,13] []

getDataFileName :: FilePath -> IO FilePath
getDataFileName name = do
  dir <- getDataDir
  return (dir `joinFileName` name)

getBinDir, getLibDir, getDynLibDir, getDataDir, getLibexecDir, getSysconfDir :: IO FilePath




bindir, libdir, dynlibdir, datadir, libexecdir, sysconfdir :: FilePath
bindir     = "/Users/spohl/.cabal/store/ghc-9.14.1-ea4f/nplt-1.6.13-7bea097b/bin"
libdir     = "/Users/spohl/.cabal/store/ghc-9.14.1-ea4f/nplt-1.6.13-7bea097b/lib"
dynlibdir  = "/Users/spohl/.cabal/store/ghc-9.14.1-ea4f/lib"
datadir    = "/Users/spohl/.cabal/store/ghc-9.14.1-ea4f/nplt-1.6.13-7bea097b/share"
libexecdir = "/Users/spohl/.cabal/store/ghc-9.14.1-ea4f/nplt-1.6.13-7bea097b/libexec"
sysconfdir = "/Users/spohl/.cabal/store/ghc-9.14.1-ea4f/nplt-1.6.13-7bea097b/etc"

getBinDir     = catchIO (getEnv "uniplate_bindir")     (\_ -> return bindir)
getLibDir     = catchIO (getEnv "uniplate_libdir")     (\_ -> return libdir)
getDynLibDir  = catchIO (getEnv "uniplate_dynlibdir")  (\_ -> return dynlibdir)
getDataDir    = catchIO (getEnv "uniplate_datadir")    (\_ -> return datadir)
getLibexecDir = catchIO (getEnv "uniplate_libexecdir") (\_ -> return libexecdir)
getSysconfDir = catchIO (getEnv "uniplate_sysconfdir") (\_ -> return sysconfdir)



joinFileName :: String -> String -> FilePath
joinFileName ""  fname = fname
joinFileName "." fname = fname
joinFileName dir ""    = dir
joinFileName dir fname
  | isPathSeparator (List.last dir) = dir ++ fname
  | otherwise                       = dir ++ pathSeparator : fname

pathSeparator :: Char
pathSeparator = '/'

isPathSeparator :: Char -> Bool
isPathSeparator c = c == '/'
