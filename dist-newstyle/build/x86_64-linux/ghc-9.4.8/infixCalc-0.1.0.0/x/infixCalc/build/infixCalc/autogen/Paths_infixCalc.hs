{-# LANGUAGE CPP #-}
{-# LANGUAGE NoRebindableSyntax #-}
{-# OPTIONS_GHC -fno-warn-missing-import-lists #-}
{-# OPTIONS_GHC -w #-}
module Paths_infixCalc (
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
bindir     = "/home/seth/.cabal/bin"
libdir     = "/home/seth/.cabal/lib/x86_64-linux-ghc-9.4.8/infixCalc-0.1.0.0-inplace-infixCalc"
dynlibdir  = "/home/seth/.cabal/lib/x86_64-linux-ghc-9.4.8"
datadir    = "/home/seth/.cabal/share/x86_64-linux-ghc-9.4.8/infixCalc-0.1.0.0"
libexecdir = "/home/seth/.cabal/libexec/x86_64-linux-ghc-9.4.8/infixCalc-0.1.0.0"
sysconfdir = "/home/seth/.cabal/etc"

getBinDir     = catchIO (getEnv "infixCalc_bindir")     (\_ -> return bindir)
getLibDir     = catchIO (getEnv "infixCalc_libdir")     (\_ -> return libdir)
getDynLibDir  = catchIO (getEnv "infixCalc_dynlibdir")  (\_ -> return dynlibdir)
getDataDir    = catchIO (getEnv "infixCalc_datadir")    (\_ -> return datadir)
getLibexecDir = catchIO (getEnv "infixCalc_libexecdir") (\_ -> return libexecdir)
getSysconfDir = catchIO (getEnv "infixCalc_sysconfdir") (\_ -> return sysconfdir)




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
