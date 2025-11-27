--
-- INFOB3CC Concurrency
-- Practical 1: IBAN calculator
--
-- http://ics.uu.nl/docs/vakken/b3cc/assessment.html
--
-- cabal run iban-calculator -- 274856170 274856190 11 4 count
-- cabal run iban-test -- -p count
{-# OPTIONS_GHC -Wno-unused-imports #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Redundant bracket" #-}
{-# HLINT ignore "Use when" #-}

module IBAN (

  Mode(..), Config(..),
  count, list, search

) where

import Control.Concurrent
import Crypto.Hash.SHA1
import Data.Atomics                                       ( readForCAS, casIORef, peekTicket )
import Data.IORef
import Data.List                                          ( elemIndex, foldl' )
import Data.Word
import Data.Maybe                                         ( fromJust )
import System.Environment
import System.IO
import Data.ByteString.Char8                              ( ByteString )
import qualified Data.ByteString                          as B
import qualified Data.ByteString.Char8                    as B8

-- -----------------------------------------------------------------------------
-- 0. m-test
-- -----------------------------------------------------------------------------

mtest :: Int -> Int -> Bool
mtest m number = (calcTotal 1 number) `mod` m == 0 --calculate the total of the number by multiplying every digit by their weight. Start at weight 1 for the rightmost digit
  where
    calcTotal :: Int -> Int -> Int
    calcTotal _ 0 = 0
    calcTotal position remaining = (remaining `mod` 10) * position + calcTotal (position+1) (remaining `div` 10) --Recursively calculate the total of the number and add everything together.


-- -----------------------------------------------------------------------------
-- 1. Counting mode (3pt)
-- -----------------------------------------------------------------------------

count :: Config -> IO Int
count config = do
  result <- newIORef 0

  forkThreads threads (worker result) -- pass the ioref as argument
  readIORef result
  where
    lowerBound = cfgLower config
    upperBound = cfgUpper config
    m = cfgModulus config
    threads = cfgThreads config

    range = upperBound - lowerBound
    rangePerThread = range `div` threads
    remainder = range `mod` threads

    worker :: IORef Int -> Int -> IO ()
    worker resultRef index =
      do
        _ <- evaluate threadCount -- as the assignment says, to prevent doing work in CAS loop. Shouldnt be necessary because i use strict foldl', but whatever.
        casLoop
      where
        baseOffset = if index < remainder then index * rangePerThread + index else index * rangePerThread + remainder -- calculate the offset of where to start this threads' chunk. If the index is smaller than the remainder it should have an extra +1 per index
        chunkSize = if index < remainder then rangePerThread + 1 else rangePerThread -- calculate the chunkSize of where to end this threads' chunk. If the index is smaller than the remainder it should have an extra +1 per index
        threadLowerBound = lowerBound + baseOffset
        threadUpperBound = threadLowerBound + chunkSize

        threadCount = foldl' (\acc x -> if mtest m x then acc + 1 else acc) 0 [threadLowerBound .. threadUpperBound - 1] -- use strict foldl' because with foldr (what i had initially) the memory spikes A LOT with large chunks
        casLoop :: IO ()
        casLoop = do
          ticket <- readForCAS resultRef
          let old = peekTicket ticket
          let new = old + threadCount
          (success, _) <- casIORef resultRef ticket new
          if success then return () else casLoop

-- b = inclusive lower limit :: Int
-- e = exclusive upper limit :: Int
-- m = modulus for m test :: Int
-- p = number of threads the program must use :: Int

-- -----------------------------------------------------------------------------
-- 2. List mode (3pt)
-- -----------------------------------------------------------------------------
-- cabal run iban-calculator -- 274856170 274856190 11 4 list

list :: Handle -> Config -> IO ()
list handle config = do
  lineNumber <- newMVar 1

  forkThreads threads (worker lineNumber) -- pass the MVar as argument
  where
    lowerBound = cfgLower config
    upperBound = cfgUpper config
    m = cfgModulus config
    threads = cfgThreads config

    range = upperBound - lowerBound
    rangePerThread = range `div` threads
    remainder = range `mod` threads

    worker :: MVar Int -> Int -> IO ()
    worker lineNumber index =
      do
        loopOverArray [threadLowerBound .. threadUpperBound - 1] -- because we need to immediately print the number when its found i made a function that recursively traverses the array and calls a helper print function to immediately print it
        return ()
      where
        baseOffset = if index < remainder then index * rangePerThread + index else index * rangePerThread + remainder -- calculate the offset of where to start this threads' chunk. If the index is smaller than the remainder it should have an extra +1 per index
        chunkSize = if index < remainder then rangePerThread + 1 else rangePerThread -- calculate the chunkSize of where to end this threads' chunk. If the index is smaller than the remainder it should have an extra +1 per index
        threadLowerBound = lowerBound + baseOffset
        threadUpperBound = threadLowerBound + chunkSize

        loopOverArray :: [Int] -> IO ()
        loopOverArray [] = do return ()
        loopOverArray (x : xs)
          | mtest m x = do
              helperPrint x
              loopOverArray xs
          | otherwise = loopOverArray xs

        helperPrint :: Int -> IO ()
        helperPrint number = do
          line <- takeMVar lineNumber
          hPutStrLn handle (show line ++ " " ++ show number) -- by putting the hputstrln inside the takeMVar and putMVar this guarantees it wont get messed up.
          putMVar lineNumber (line + 1)

-- -----------------------------------------------------------------------------
-- 3. Search mode (4pt)
-- -----------------------------------------------------------------------------
-- cabal run iban-calculator -- 274856170 274856190 11 4 search c736ca9048d0967a27ec3833832f7ffb571ebd2f
-- cabal run iban-calculator -- 274856170 274856190 11 4 search 77ba9cd915c8e359d9733edcfe9c61e5aca92afb

search :: Config -> ByteString -> IO (Maybe Int) --dont even ask what monster ive created
search config query = do
  resultMVar <- newMVar Nothing --initialize the resultMVar as Nothing. If a thread finds an answer it will update the MVar to the number. This way we can just return the resultMVar without having to update it to Nothing if the queue is exhausted.
  queue <- newQueue
  itemsInQueue <- newIORef 1 --start with 1 item because we enqueue the lowerbound and upperbound ourselves
  stopFlag <- newIORef False

  enqueue queue (lowerBound, upperBound - 1) -- enqueue the initial tuple with lowerbound and upperbound. Threads can take this out and put parts back in. Upperbound minus 1 because its exclusive

  forkThreads threads (worker resultMVar queue itemsInQueue stopFlag)

  readMVar resultMVar

  where
    lowerBound = cfgLower config
    upperBound = cfgUpper config
    m = cfgModulus config
    threads = cfgThreads config

    worker :: MVar (Maybe Int) -> Queue (Int, Int) -> IORef Int -> IORef Bool -> Int -> IO ()
    worker resultMVar queue itemsInQueue stopFlag _ = loop --index of the worker doesnt matter
      where
        loop = do
          currentStates <- readMVar resultMVar
          case currentStates of
            Just _ -> return () -- if the resultMVar is anything except Nothing the answer has been found by another thread and we can terminate the search process. This is the early stopping the excercise wanted
            Nothing -> do -- continue looking
              (startRange, endRange) <- getRange
              if (startRange, endRange) == (0, 0) -- Stop the process. 0,0 is like a signal to every thread that the thread can stop working
                then return ()
                else do
                  handleRange (startRange, endRange)
                  remainingItems <- atomicModifyIORef' itemsInQueue (\x -> (x - 1, x - 1))
                  if remainingItems == 0
                    then enqueue queue (0, 0) --if there are 0 items left in the queue we know the entire range has been analyzed and we return 0,0 to signal the thread is allowed to stop working
                    else return ()

                  loop

        getRange :: IO (Int, Int)
        getRange = do
          (low, high) <- dequeue queue

          if (low, high) == (0, 0)
            then do
              enqueue queue (0, 0) -- put it back in the queue so other threads can also stop. This is to prevent a deadlock where other threads are waiting to dequeue something.
              return (0, 0)
            else do
              let range = high - low
              let chunkSize = 1000
              if range <= chunkSize
                then return (low, high)
                else do
                  let newStart = low + chunkSize
                  let halfWay = newStart + ((high - newStart) `div` 2)

                  atomicModifyIORef' itemsInQueue (\x -> (x + 2, ()))
                  enqueue queue (newStart, halfWay)
                  enqueue queue (halfWay + 1, high)

                  return (low, newStart - 1)

        handleRange :: (Int, Int) -> IO ()
        handleRange (startRange, endRange) = do
          loopOverArray [startRange .. endRange]
          return ()

        loopOverArray :: [Int] -> IO ()
        loopOverArray [] = do return ()
        loopOverArray (x : xs) = do
          stop <- readIORef stopFlag --this is better and quicker than what i had before (see below), because it doesnt block with an ioref, so everything is much quicker
          --stop <- if x `mod` 1000 == 0
            --        then do
              --        currentStates <- readMVar resultMVar
                --      case currentStates of
                  --      Just _ -> return True -- if the resultMVar is anything except Nothing the answer has been found by another thread and we can terminate the search process. This is the early stopping the excercise wanted
                    --    Nothing -> return False
                    --else return False

          if stop
            then return ()
            else if mtest m x && checkHash query (show x) --if the number passes the m test, we check if the hash is the same as the hash we are looking for. If this is the case we can call the updateResult function, which will update the resultMVar and start a domino-effect terminating all threads. If the hashes dont match we continue looking.
                    then updateResult x 
                    else loopOverArray xs

          -- This was what it was before the early stopping INSIDE the loop function:
          -- loopOverArray :: [Int] -> IO ()
          -- loopOverArray [] 
          --    | mtest m x = if checkHash query (show x) then do updateResult x else loopOverArray xs --if the number passes the m test, we check if the hash is the same as the hash we are looking for. If this is the case we can call the updateResult function, which will update the resultMVar and start a domino-effect terminating all threads. If the hashes dont match we continue looking.
          --    | otherwise = loopOverArray xs --if the number doesnt pass the m test we continue looking

        updateResult :: Int -> IO ()
        updateResult number = do
          _ <- takeMVar resultMVar -- we basically swap the "Nothing" inside the MVar for the actual number we found. This also immediately acts as a way to tell all threads the answer has been found
          putMVar resultMVar (Just number)

          writeIORef stopFlag True
          enqueue queue (0, 0)

--data, types, newQueue and enqueue like in the lecture slides
data Queue a =
  Queue (MVar (List a))
        (MVar (List a))

type List a = MVar (Item a)
data Item a = Item a (List a)

newQueue :: IO (Queue a)
newQueue = do
  hole      <- newEmptyMVar
  readLock  <- newMVar hole
  writeLock <- newMVar hole
  return (Queue readLock writeLock)

enqueue :: Queue a -> a -> IO ()
enqueue (Queue _ writeLock) val = do
  newHole <- newEmptyMVar
  let item = Item val newHole
  oldHole <- takeMVar writeLock
  putMVar oldHole item
  putMVar writeLock newHole

dequeue :: Queue a -> IO a --dequeue implemented myself
dequeue (Queue readLock _) = do
  readEnd <- takeMVar readLock --takes the readlock (and thus preventing other threads from taking it)
  (Item val next) <- takeMVar readEnd --the readEnd is an item with a value and a next in line
  putMVar readLock next --put the readLock mvar on the next in queue. Pretty much moving one along the line
  return val

-- -----------------------------------------------------------------------------
-- Starting framework
-- -----------------------------------------------------------------------------

data Mode = Count | List | Search ByteString
  deriving Show

data Config = Config
  { cfgLower   :: !Int
  , cfgUpper   :: !Int
  , cfgModulus :: !Int
  , cfgThreads :: !Int
  }
  deriving Show

-- Evaluates a term, before continuing with the next IO operation.
--
evaluate :: a -> IO ()
evaluate x = x `seq` return ()

-- Forks 'n' threads. Waits until those threads have finished. Each thread
-- runs the supplied function given its thread ID in the range [0..n).
--
forkThreads :: Int -> (Int -> IO ()) -> IO ()
forkThreads n work = do
  -- Fork the threads and create a list of the MVars which
  -- per thread tell whether the work has finished.
  finishVars <- mapM work' [0 .. n - 1]
  -- Wait on all MVars
  mapM_ takeMVar finishVars
  where
    work' :: Int -> IO (MVar ())
    work' index = do
      var <- newEmptyMVar
      _   <- forkOn index (work index >> putMVar var ())
      return var

-- Checks whether 'value' has the expected hash.
--
checkHash :: ByteString -> String -> Bool
checkHash expected value = expected == hash (B8.pack value)
