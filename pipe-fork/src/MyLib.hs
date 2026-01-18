{-# LANGUAGE ScopedTypeVariables #-}

module MyLib (someFunc) where

import Control.Exception (bracket)
import Control.Monad (void)
import System.IO (
  BufferMode (LineBuffering),
  Handle,
  IOMode (ReadMode, WriteMode),
  hClose,
  hFlush,
  hGetLine,
  hPutStrLn,
  hSetBuffering,
 )
import System.Posix.IO (
  closeFd,
  createPipe,
  fdToHandle,
 )
import System.Posix.Process (forkProcess, getProcessID, getProcessStatus)
import System.Posix.Types (Fd, ProcessID)

-- Convert an FD into a text Handle with sane buffering for line-based IPC.
fdToTextHandle :: IOMode -> Fd -> IO Handle
fdToTextHandle _mode fd = do
  h <- fdToHandle fd
  -- LineBuffering makes hPutStrLn flush on newline in most cases,
  -- but we still explicitly hFlush after writes to be crystal clear.
  hSetBuffering h LineBuffering
  pure h

someFunc :: IO ()
someFunc = do
  -- Pipe A: parent writes, child reads
  (p2cReadFd, p2cWriteFd) <- createPipe
  -- Pipe B: child writes, parent reads
  (c2pReadFd, c2pWriteFd) <- createPipe

  childPid <- forkProcess $ childProcess p2cReadFd p2cWriteFd c2pReadFd c2pWriteFd

  -- Parent process: close the ends it doesn't use
  closeFd p2cReadFd
  closeFd c2pWriteFd

  -- Turn the FDs we DO use into Handles
  p2cWriteH <- fdToTextHandle WriteMode p2cWriteFd
  c2pReadH <- fdToTextHandle ReadMode c2pReadFd

  putStrLn $ "parent: forked child PID=" ++ show childPid

  -- Send one line to child
  let msg = "ping"
  hPutStrLn p2cWriteH msg
  hFlush p2cWriteH
  putStrLn $ "parent: sent: " ++ msg

  -- Read reply from child
  reply <- hGetLine c2pReadH
  putStrLn $ "parent: got:  " ++ reply

  -- Clean shutdown: close our pipe ends
  hClose p2cWriteH
  hClose c2pReadH

  -- Reap child (avoid zombie process)
  void $ getProcessStatus True False childPid
  putStrLn "parent: child reaped, done."

childProcess :: Fd -> Fd -> Fd -> Fd -> IO ()
childProcess p2cReadFd p2cWriteFd c2pReadFd c2pWriteFd = do
  -- Child process: close the ends it doesn't use
  closeFd p2cWriteFd
  closeFd c2pReadFd

  p2cReadH <- fdToTextHandle ReadMode p2cReadFd
  c2pWriteH <- fdToTextHandle WriteMode c2pWriteFd

  pid <- getProcessID
  -- Read one line from parent
  line <- hGetLine p2cReadH

  let out = "ack from child " ++ show pid ++ ": " ++ line
  hPutStrLn c2pWriteH out
  hFlush c2pWriteH

  -- Close handles so parent sees EOF if it keeps reading
  hClose p2cReadH
  hClose c2pWriteH
