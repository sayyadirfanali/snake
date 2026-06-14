module Main where

import Control.Concurrent
import Control.Monad
import Control.Monad.State
import System.Console.ANSI
import System.Exit
import System.IO
import System.Random

-- Data
type Row   = Int
type Col   = Int
type Size  = (Int, Int)
type Point = (Int, Int)
type Head  = Point
type Food  = Point
type Snake = [Point]
type Score = Int

data Direction = U | R | D | L
  deriving (Eq, Show)

data Game = Game {
    gSize       :: Size       -- size
  , gFood       :: Food       -- food
  , gSnake      :: Snake      -- snake
  , gDirection  :: Direction  -- direction
  , gScore      :: Score      -- score
} deriving Show

mkGame :: IO Game
mkGame = do
  Just (mrow, mcol) <- getTerminalSize
  frow <- randomRIO (1, mrow - 1)
  fcol <- randomRIO (1, mcol - 1)
  return $ Game {
    gSize       = (mrow, mcol)
  , gFood       = (frow, fcol)
  , gSnake      = zip (repeat 10) [12 .. 30]
  , gDirection  = L
  , gScore      = 0
  }

type World a = StateT Game IO a

-- Render
renderChar :: Char -> (Row, Col) -> IO ()
renderChar char (row, col) = do
  setCursorPosition row col
  putChar char

renderFood :: World ()
renderFood = do
  -- g <- get
  -- let food = gFood g
  food <- gets gFood
  liftIO (renderChar '@' food)

renderSnake :: World ()
renderSnake = do
  snake <- gets gSnake
  liftIO $ do
    renderChar 'o' (head snake)
    forM_ (tail snake) (renderChar 'x')

renderScore :: World ()
renderScore = do
  score        <- gets gScore
  (mrow, mcol) <- gets gSize
  liftIO $ do
    setCursorPosition mrow 0
    putStr (show score)

renderGame :: World ()
renderGame = do
  liftIO clearScreen
  renderFood
  renderSnake
  renderScore

renderOver :: World ()
renderOver = do
  (mrow, mcol) <- gets gSize
  liftIO $ do
    setCursorPosition (div mrow 2 - 1) ((div mcol 2) - 4)
    putStr "Game Over"
    threadDelay (2 * 10 ^ 5)
    clearScreen
    threadDelay (2 * 10 ^ 5)
  renderGame
  renderOver

-- Controller
moveHead :: Head -> Size -> Direction -> Head
moveHead (hr, hc) (mr, mc) D = if (hr == mr - 1) then (1, hc) else (hr + 1, hc)
moveHead (hr, hc) (mr, mc) L = if (hc == 1) then (hr, mc - 1) else (hr, hc - 1)
moveHead (hr, hc) (mr, mc) R = if (hc == mc - 1) then (hr, 1)      else (hr, hc + 1)
moveHead (hr, hc) (mr, mc) U = if (hr == 1)      then (mr - 1, hc) else (hr - 1, hc)

canEat :: World Bool
canEat = do
  food      <- gets gFood
  snake     <- gets gSnake
  size      <- gets gSize
  direction <- gets gDirection
  let newHead = moveHead (head snake) size direction
  return (food == newHead)

moveSnake :: World (Bool, Bool)
moveSnake = do
  oldSnake    <- gets gSnake
  size        <- gets gSize
  direction   <- gets gDirection
  shouldGrow  <- canEat
  let newHead  = moveHead (head oldSnake) size direction
      newBody  = if shouldGrow then oldSnake else (init oldSnake)
      isDead   = elem newHead (init oldSnake)
  modify $ \g -> g {
    gSnake = newHead : newBody,
    gScore = if shouldGrow then (gScore g + 1) else (gScore g)
  }
  return (shouldGrow, isDead)

spawnFood :: World ()
spawnFood = do
  (mrow, mcol) <- gets gSize
  frow <- liftIO $ randomRIO (1, mrow - 1)
  fcol <- liftIO $ randomRIO (1, mcol - 1)
  modify $ \g -> g { gFood = (frow, fcol) }

handleInput :: World ()
handleInput = do
  move <- liftIO getChar
  case lookup move [('h', L), ('j', D), ('k', U), ('l', R)] of
    Nothing -> when (move == 'q') (liftIO exitSuccess) -- quit
    Just newDirection -> do
      oldDirection <- gets gDirection
      let validMove = not (elem (oldDirection, newDirection) [(D, U), (U, D), (L, R), (R, L)])
      when validMove (modify (\g -> g { gDirection = newDirection }))

playGame :: World ()
playGame = do
  (ateFood, isDead) <- moveSnake
  if isDead then renderOver
  else do
    when ateFood spawnFood -- if ateFood then spawnFood else return ()
    renderGame
    isInput <- liftIO (hWaitForInput stdin 100)
    when isInput handleInput
    playGame

---

main :: IO ()
main = do
  g <- mkGame
  hSetBuffering stdin NoBuffering
  hSetBuffering stdout NoBuffering
  clearScreen
  runStateT playGame g
  _ <- getChar
  return ()
