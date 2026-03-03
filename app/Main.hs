{-# LANGUAGE FlexibleContexts #-}

module Main where
import System.Console.Terminal.Size

import Data.Matrix (Matrix)
import qualified Data.Matrix as M
import Control.Monad (when, forM_)

import System.IO
import System.Timeout (timeout)

import Control.Monad.State
import Control.Monad.IO.Class

-------------------------------------
-- Context data type and functions --
-------------------------------------

data Context = Context
  { grid     :: Matrix Bool
  , ptrCol   :: Int
  , ptrRow   :: Int
  , isPaused :: Bool
  , step     :: Int
  , timeoutDuration :: Int
  , isRunning :: Bool
  }
  deriving (Show)

newContext :: (Int, Int) -> Context
newContext (rows, cols) = Context
    { grid     = M.matrix rows cols (const False)
    , ptrCol   = cols `div` 2
    , ptrRow   = rows `div` 2
    , isPaused = True
    , step     = 0
    , timeoutDuration = 166667 -- microseconds 1/6th of a second
    , isRunning = True
    }

newContextCheckerBoard :: (Int, Int) -> Context
newContextCheckerBoard (rows, cols) = Context
    { grid     = M.matrix rows cols (\(c, r) -> even (c + r))
    , ptrCol   = cols `div` 2
    , ptrRow   = rows `div` 2
    , isPaused = True
    , step     = 0
    , timeoutDuration = 166667 -- microseconds 1/6th of a second
    , isRunning = True
    }

getTerminalSizedContext :: Int -> ((Int, Int) -> Context) -> IO Context
getTerminalSizedContext offset f = do
  (r, c) <- getDimensions
  return $ f (r - offset, c `div` 2)

getTitle :: Context -> String
getTitle ctx = "Move with W/A/S/D, P to pause, Q to quit, E to speed up, R to speed down | step = " ++ show (step ctx) ++ " | " ++ (if isPaused ctx then "(paused)" else "(running)")

--------------------------
-- Pure logic functions --
--------------------------

-- if is not and cell under is off move under. if either bottom left or right is off move there. if not do nothing
updateCell :: Matrix Bool -> (Int, Int) -> Matrix Bool
updateCell m (row, col)
    | not (M.unsafeGet row col m) = m
    | row == M.nrows m            = m
    | otherwise                   = move m (whereToMove m (row, col))
    where
        move :: Matrix Bool -> ((Int, Int), (Int,Int)) -> Matrix Bool
        move m (prev, next)
          | prev == next = m
          | otherwise = M.setElem False prev $ M.setElem True next m

        whereToMove :: Matrix Bool -> (Int, Int) -> ((Int, Int), (Int,Int))
        whereToMove m (row, col)
            | not bottom = ((row, col), (row + 1, col))
            | not left = ((row, col), (row + 1, ((col - 1 - 1) `mod` (M.ncols m) + 1)))
            | not right = ((row, col), (row + 1, ((col + 1 - 1) `mod` (M.ncols m) + 1)))
            | otherwise = ((row, col), (row, col))
          where
            bottom = M.unsafeGet (row + 1) col m
            left = M.unsafeGet (row + 1) ((col - 1 - 1) `mod` (M.ncols m) + 1) m
            right = M.unsafeGet (row + 1) ((col + 1 - 1) `mod` (M.ncols m) + 1) m

nextMatrixState :: Matrix Bool -> Matrix Bool
nextMatrixState m = go [(r,c) | r <- reverse [1..M.nrows m] , c <- reverse [1..M.ncols m]] m
  where
    go :: [(Int, Int)] -> Matrix Bool -> Matrix Bool
    go [] m = m
    go (x:xs) m = go xs (updateCell m x)

------------------
-- IO functions --
------------------

getCell :: Bool -> Bool -> String
getCell ptr alive  = (getColor) ++ (getPtr) ++ "\ESC[0m"
  where
    getColor = if alive then "\ESC[30;47m" else "\ESC[37;40m" -- ON: white bg, black fg OFF: black bg, white fg
    getPtr = if ptr then "◀▶" else "  "

clearAndDraw :: Int -> Matrix Bool -> IO ()
clearAndDraw verticalOffset grid = do
    putStr "\ESC[2J\ESC[H"
    forM_ [1..verticalOffset] $ \_ -> putStrLn ""
    putStrLn $ unlines (map toLine (M.toLists grid))
  where
    toLine :: [Bool] -> String
    toLine = concatMap (getCell False)

updateCellOnScreen :: Int -> (Int, Int) -> (Int, Int) -> Bool -> IO ()
updateCellOnScreen verticalOffset ptr (row, col) isAlive =
  putStr $
    "\ESC[" ++ show (row + verticalOffset) ++ ";" ++ show (col * 2) ++ "H"
    ++ (getCell (ptr == (row, col)) isAlive)

updateOnScreenWithOffsetApplied :: (Int, Int) -> (Int, Int) -> Bool -> IO ()
updateOnScreenWithOffsetApplied = updateCellOnScreen 3

updateCellOnScreenIffDifferent
  :: Matrix Bool
  -> Matrix Bool
  -> (Int, Int) -- old ptr
  -> (Int, Int) -- new ptr
  -> (Int, Int) -- cell to draw
  -> IO ()
updateCellOnScreenIffDifferent oldM newM oldptr ptr (row, col) = when (oldSt /= newSt || ptr == (row, col) || oldptr == (row, col)) $ updateOnScreenWithOffsetApplied ptr (row, col) newSt
    where
        oldSt = M.unsafeGet row col oldM
        newSt = M.unsafeGet row col newM

updateScreen :: (Int, Int) -> (Int, Int) -> Matrix Bool -> Matrix Bool -> IO ()
updateScreen oldptr ptr oldM newM = forM_ [(r, c) | r <- [1..M.nrows oldM], c <- [1..M.ncols oldM]] (updateCellOnScreenIffDifferent oldM newM oldptr ptr) >> hFlush stdout

getDimensions :: IO (Int, Int)
getDimensions = do
  sz <- size
  case sz of
    Just (Window rows cols) -> return (rows, cols)
    Nothing -> error "Unable to determine terminal size."


updateUI :: String -> IO ()
updateUI str = do
  (h,w) <- getDimensions
  let padding = replicate ((w - length str) `div` 2 - 1) '='
  let final = padding ++ " " ++ str ++ " " ++ padding
  let finalPadded = if (length final < w) then final ++ "=" else final
  putStr "\ESC[0;0H"  -- move cursor to top-left
  putStrLn $ replicate w '='
  putStrLn finalPadded
  putStrLn $ replicate w '='

-------------------------------
-- Main loop and entry point --
-------------------------------

stepGame :: (MonadState Context m) => m ()
stepGame = do
  ctx <- get
  when (not (isPaused ctx)) $ do
    put ctx { grid = nextMatrixState (grid ctx), step = step ctx + 1 }

action :: (MonadState Context m) => Maybe Char -> m ()
action Nothing = pure ()
action (Just c) = do
  ctx <- get
  case c of
    'p' -> put ctx { isPaused = not (isPaused ctx) }
    'w' -> put ctx { ptrRow = max 1 (ptrRow ctx - 1) }
    's' -> put ctx { ptrRow = min (M.nrows (grid ctx)) (ptrRow ctx + 1) }
    'a' -> put ctx { ptrCol = max 1 (ptrCol ctx - 1) }
    'd' -> put ctx { ptrCol = min (M.ncols (grid ctx)) (ptrCol ctx + 1) }
    ' ' -> put ctx { grid = M.setElem (not (M.unsafeGet (ptrRow ctx) (ptrCol ctx) (grid ctx))) (ptrRow ctx, ptrCol ctx) (grid ctx) }
    'q' -> put ctx { isRunning = False }
    'e' -> put ctx { timeoutDuration = (timeoutDuration ctx `div` 2) }
    'r' -> put ctx { timeoutDuration = (timeoutDuration ctx * 2) }
    _   -> pure ()

loop :: (MonadState Context m, MonadIO m) => m ()
loop = do
  ctxOld <- get
  let oldGrid = grid ctxOld

  input <- liftIO $
      timeout (timeoutDuration ctxOld) getChar

  action input

  when (not (isPaused ctxOld)) stepGame

  ctxNew <- get
  let newGrid = grid ctxNew

  let ptr = if (isPaused ctxNew) then (ptrRow ctxNew, ptrCol ctxNew) else (0,0)

  liftIO $ do
    updateUI (getTitle ctxNew)
    updateScreen (ptrRow ctxOld, ptrCol ctxOld)
                 ptr
                 oldGrid
                 newGrid
      
  when (isRunning ctxNew) loop


main :: IO ()
main = do

    -- prepere terminal for non-blocking input
    oldBuffering <- hGetBuffering stdin
    oldEcho      <- hGetEcho stdin
    hSetBuffering stdin NoBuffering
    hSetEcho stdin False
    putStr "\ESC[?25l"  -- hide cursor

    -- run automaton loop
    ctx <- getTerminalSizedContext 3 newContext
    clearAndDraw 3 (grid ctx)
    runStateT loop ctx


    -- restore terminal settings
    putStr "\ESC[?25h"  -- show cursor
    hSetBuffering stdin oldBuffering
    hSetEcho stdin oldEcho

