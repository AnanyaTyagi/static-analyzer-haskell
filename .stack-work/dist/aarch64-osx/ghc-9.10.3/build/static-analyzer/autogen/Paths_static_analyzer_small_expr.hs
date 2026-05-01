{-# LANGUAGE CPP #-}
{-# LANGUAGE NoRebindableSyntax #-}
#if __GLASGOW_HASKELL__ >= 810
{-# OPTIONS_GHC -Wno-prepositive-qualified-module #-}
#endif
{-# OPTIONS_GHC -fno-warn-missing-import-lists #-}
{-# OPTIONS_GHC -w #-}
module Paths_static_analyzer_small_expr (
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
version = Version [0,1,0,0] []

getDataFileName :: FilePath -> IO FilePath
getDataFileName name = do
  dir <- getDataDir
  return (dir `joinFileName` name)

getBinDir, getLibDir, getDynLibDir, getDataDir, getLibexecDir, getSysconfDir :: IO FilePath




bindir, libdir, dynlibdir, datadir, libexecdir, sysconfdir :: FilePath
bindir     = "/Users/AnanyaTyagi/Desktop/static-analyzer-small-expr/.stack-work/install/aarch64-osx/9d587fe3e660fcebf00d427b7d688903c3628ba9fb92ce9db26c981fb4ce4ac4/9.10.3/bin"
libdir     = "/Users/AnanyaTyagi/Desktop/static-analyzer-small-expr/.stack-work/install/aarch64-osx/9d587fe3e660fcebf00d427b7d688903c3628ba9fb92ce9db26c981fb4ce4ac4/9.10.3/lib/aarch64-osx-ghc-9.10.3-fe9c/static-analyzer-small-expr-0.1.0.0-ACPSNRD7z2iIGKpylOg9HA-static-analyzer"
dynlibdir  = "/Users/AnanyaTyagi/Desktop/static-analyzer-small-expr/.stack-work/install/aarch64-osx/9d587fe3e660fcebf00d427b7d688903c3628ba9fb92ce9db26c981fb4ce4ac4/9.10.3/lib/aarch64-osx-ghc-9.10.3-fe9c"
datadir    = "/Users/AnanyaTyagi/Desktop/static-analyzer-small-expr/.stack-work/install/aarch64-osx/9d587fe3e660fcebf00d427b7d688903c3628ba9fb92ce9db26c981fb4ce4ac4/9.10.3/share/aarch64-osx-ghc-9.10.3-fe9c/static-analyzer-small-expr-0.1.0.0"
libexecdir = "/Users/AnanyaTyagi/Desktop/static-analyzer-small-expr/.stack-work/install/aarch64-osx/9d587fe3e660fcebf00d427b7d688903c3628ba9fb92ce9db26c981fb4ce4ac4/9.10.3/libexec/aarch64-osx-ghc-9.10.3-fe9c/static-analyzer-small-expr-0.1.0.0"
sysconfdir = "/Users/AnanyaTyagi/Desktop/static-analyzer-small-expr/.stack-work/install/aarch64-osx/9d587fe3e660fcebf00d427b7d688903c3628ba9fb92ce9db26c981fb4ce4ac4/9.10.3/etc"

getBinDir     = catchIO (getEnv "static_analyzer_small_expr_bindir")     (\_ -> return bindir)
getLibDir     = catchIO (getEnv "static_analyzer_small_expr_libdir")     (\_ -> return libdir)
getDynLibDir  = catchIO (getEnv "static_analyzer_small_expr_dynlibdir")  (\_ -> return dynlibdir)
getDataDir    = catchIO (getEnv "static_analyzer_small_expr_datadir")    (\_ -> return datadir)
getLibexecDir = catchIO (getEnv "static_analyzer_small_expr_libexecdir") (\_ -> return libexecdir)
getSysconfDir = catchIO (getEnv "static_analyzer_small_expr_sysconfdir") (\_ -> return sysconfdir)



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
