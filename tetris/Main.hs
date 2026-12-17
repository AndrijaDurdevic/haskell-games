

module Main(main) where

import Graphics.Gloss
import System.Random
import Graphics.Gloss.Interface.IO.Game

main :: IO ()
main = do
    --display window background drawing
    
    --animate window background frame
      --where
        --frame :: Float -> Picture
        --frame seconds = render $ move seconds initialState
        
    gen <- getStdGen
        
    --simulate window background fps (initialState gen) render update
    
    play window background fps (initialState gen) render handleKeys update
----------------------------------------------------------------
window :: Display
window = InWindow "Tetris" (1000, 900) (100, 100)

background :: Color
background = white

myColor :: Color
myColor = makeColor 0.7 0.85 0 1

yourColor :: Color
yourColor = makeColor 0.5 0 0.125 1

--drawing :: Picture
--drawing = Pictures [filledSquares, horizontalLines, verticalLines]

gridWidth :: Float
gridWidth = 400

gridHeight :: Float
gridHeight = 800

horizontalLines :: Picture
horizontalLines = Pictures [line [(x1, y), (x2, y)] | y <- [startY, (startY + cellHeight) .. endY]]   --same thing as [3,6..20] == [3,6,9,12,15,18]
  where
    x1 = -gridWidth / 2
    x2 = gridWidth / 2
    startY = -gridHeight / 2
    endY = gridHeight / 2
    cellHeight = gridHeight / 20

verticalLines :: Picture
verticalLines = Pictures [line [(x, y1), (x, y2)] | x <- [startX, (startX + cellWidth) .. endX]]
  where
    y1 = -gridHeight / 2
    y2 = gridHeight / 2
    startX = -gridWidth / 2
    endX = gridWidth / 2
    cellWidth = gridWidth / 10
------------------------------------------------------------------------------ can be deleted
    
--filledPositions :: (Integral a, Integral b) => [(a, b)]
--filledPositions = [(0,19),(1,19),(2,19),(3,19)]

--filledSquares :: Picture
--filledSquares = Pictures [translate (-gridWidth / 2 + 20 + fromIntegral x * 40) (-gridHeight / 2 + 20 + fromIntegral y * 40)  --20 is a half of the cell height (and width)
  --                        $ color myColor $ rectangleSolid 40 40
    --                      | (x,y) <- filledPositions]
-------------------------------------------------------------------------------                          
data Tetris = Game {
  fallingPositions :: [(Int, Int)],
  droppedPositions :: [(Int, Int)],
  frameCounter :: Int,
  -- add totalCounter big int for speeding up the game
  generator :: StdGen,
  cooldown :: Int
}

initialState :: StdGen -> Tetris
initialState gen = Game {
  fallingPositions = [(19,2)],   --for some reason works well
  droppedPositions = [],
  frameCounter = 1,
  generator = gen,
  cooldown = cooldownTime
}

render :: Tetris -> Picture
render game = Pictures [fallingSquares, droppedSquares, horizontalLines, verticalLines]
  where
    fallingSquares = Pictures [translate (-gridWidth / 2 + 20 + fromIntegral x * 40) (-gridHeight / 2 + 20 + fromIntegral y * 40)  --20 is a half of the cell height (and width)
                          $ color myColor $ rectangleSolid 40 40
                          | (x,y) <- fallingPositions game, y < 20 ]
    droppedSquares = Pictures [translate (-gridWidth / 2 + 20 + fromIntegral x * 40) (-gridHeight / 2 + 20 + fromIntegral y * 40)  --20 is a half of the cell height (and width)
                          $ color yourColor $ rectangleSolid 40 40
                          | (x,y) <- droppedPositions game, y < 20 ]
-----------------------------------------------------------------------------
move :: Float -> Tetris -> Tetris
move seconds game = game { fallingPositions = 
                                      if frameCounter game > 0
                                        then fallingPositions game
                                      else if lowest (fallingPositions game) > 0  && touchesNotDown (fallingPositions game) (droppedPositions game)
                                        then [(x', y' - 1) | (x', y') <- fallingPositions game] 
                                      else randomShape (generator game) possibleShapes,  --implement random new shape
                           droppedPositions = 
                                      if frameCounter game > 0
                                        then droppedPositions game
                                      else if lowest (fallingPositions game) > 0  && touchesNotDown (fallingPositions game) (droppedPositions game)
                                        then droppedPositions game
                                      else droppedPositions game ++ fallingPositions game,
                           frameCounter = if frameCounter game == 29 then 0 else frameCounter game + 1,
                           generator = snd (randomR (0 :: Int, 55 :: Int) (generator game)),   --not sure about the significance of (0,55) but it works
                           cooldown = if cooldown game == cooldownTime then cooldown game else cooldown game + 1  }

lowest :: [(Int, Int)] -> Int
lowest x = minimum $ map snd x
  
touchesNotDown :: [(Int, Int)] -> [(Int,Int)] -> Bool
touchesNotDown list1 list2 = null [ [x,x',y,y'] | (x,y) <- list1, (x',y') <- list2, x == x', y - 1 == y' ]

possibleShapes :: [[(Int,Int)]]   --contains 4 different orientations for each shape for correct distribution
possibleShapes = [ [(3,19),(4,19),(5,19),(6,19)], [(3,19),(4,19),(5,19),(6,19)], [(4,19),(4,20),(4,21),(4,22)], [(4,19),(4,20),(4,21),(4,22)],   --straight line
                   [(4,19),(4,20),(4,21),(5,19)], [(3,19),(3,20),(4,20),(5,20)], [(5,19),(5,20),(5,21),(4,21)], [(3,19),(4,19),(5,19),(5,20)],   -- L shape
                   [(5,19),(5,20),(5,21),(4,19)], [(5,19),(3,20),(4,20),(5,20)], [(4,19),(4,20),(4,21),(5,21)], [(3,19),(4,19),(5,19),(3,20)],   --J shape
                   [(4,19),(5,19),(4,20),(5,20)], [(4,19),(5,19),(4,20),(5,20)], [(4,19),(5,19),(4,20),(5,20)], [(4,19),(5,19),(4,20),(5,20)],   --square shape
                   [(5,19),(5,20),(5,21),(4,20)], [(4,19),(3,20),(4,20),(5,20)], [(4,19),(4,20),(4,21),(5,20)], [(3,19),(4,19),(5,19),(4,20)],   --T shape
                   [(5,21),(5,20),(4,20),(4,19)], [(5,21),(5,20),(4,20),(4,19)], [(3,20),(4,20),(4,19),(5,19)], [(3,20),(4,20),(4,19),(5,19)],   --Z shape
                   [(4,21),(4,20),(5,20),(5,19)], [(4,21),(4,20),(5,20),(5,19)], [(3,19),(4,19),(4,20),(5,20)], [(3,19),(4,19),(4,20),(5,20)] ]  --S shape

randomShape :: StdGen -> [[(Int,Int)]] -> [(Int,Int)]
randomShape gen list = list !! number
                     where
                       number = fst (randomR (0,27) (gen)) 

deleteRow :: Tetris -> Tetris     --removing full rows
deleteRow game = game { droppedPositions = remove (deleted (droppedPositions game)) (droppedPositions game) }
  
deleted :: [(Int,Int)] -> [Int]    --returns a list of rows that are full
deleted positions = [ y | y <- [0..19], length [ (x, y) | x <- [0..9], (x,y) `elem` positions ] == 10 ]

remove :: [Int] -> [(Int,Int)] -> [(Int,Int)]
remove rows positions = foldr updatePosition positions rows
  where
    updatePosition row = map (\(x, y) -> if y > row then (x, y - 1) else if y < row then (x, y) else (-100, -100))  --could be improved but will not be
------------------------------------------------------------------------------
fps :: Int
fps = 60

--update :: ViewPort -> Float -> Tetris -> Tetris
--update _ seconds = deleteRow . move seconds
update :: Float -> Tetris -> Tetris
update seconds game = if or [ y >= 20 | (_, y) <- droppedPositions game ] then game else (deleteRow . move seconds) game   --game over when the stack reaches the top
----------------------------------------------------------------------------
handleKeys :: Event -> Tetris -> Tetris
handleKeys (EventKey (Char 'a') Down _ _) game = game { cooldown = if cooldown game == cooldownTime then 0 else cooldown game,
                                                        fallingPositions = 
                                                           if frameCounter game > 14 && leftmost (fallingPositions game) > 0 && cooldown game == cooldownTime
                                                                       && touchesNotLeft (fallingPositions game) (droppedPositions game)
                                                             then [(x' - 1, y') | (x', y') <- fallingPositions game]
                                                           else fallingPositions game }

handleKeys (EventKey (Char 'd') Down _ _) game = game { fallingPositions = 
                                                           if frameCounter game > 14 && rightmost (fallingPositions game) < 9
                                                                       && touchesNotRight (fallingPositions game) (droppedPositions game)
                                                             then [(x' + 1, y') | (x', y') <- fallingPositions game]
                                                           else fallingPositions game }

handleKeys (EventKey (Char 's') Down _ _) game = game { fallingPositions = 
                                                           if lowest (fallingPositions game) > 0 
                                                                       && touchesNotDown (fallingPositions game) (droppedPositions game)
                                                             then [(x', y' - 1) | (x', y') <- fallingPositions game]
                                                           else fallingPositions game }

handleKeys (EventKey (Char 'w') Down _ _) game = game { fallingPositions =
                                                           if leftmost (spinLeft (fallingPositions game)) >= 0 && rightmost (spinLeft (fallingPositions game)) <= 9
                                                                       && lowest (spinLeft (fallingPositions game)) >= 0
                                                                       && null [ p | p <- spinLeft (fallingPositions game), p `elem` droppedPositions game ]
                                                             then spinLeft (fallingPositions game)
                                                           else fallingPositions game }

handleKeys _ game = game

leftmost :: [(Int, Int)] -> Int
leftmost x = minimum $ map fst x

touchesNotLeft :: [(Int, Int)] -> [(Int,Int)] -> Bool
touchesNotLeft list1 list2 = null [ [x,x',y,y'] | (x,y) <- list1, (x',y') <- list2, x - 1 == x', y == y' ]

rightmost :: [(Int, Int)] -> Int
rightmost x = maximum $ map fst x

touchesNotRight :: [(Int, Int)] -> [(Int,Int)] -> Bool
touchesNotRight list1 list2 = null [ [x,x',y,y'] | (x,y) <- list1, (x',y') <- list2, x + 1 == x', y == y' ]

cooldownTime :: Int
cooldownTime = 10

spinLeft :: [(Int, Int)] -> [(Int,Int)]
spinLeft list = [ (x' - y + y', y' + x - x') | (x, y) <- list, (x', y') <- list, (x', y') == list !! 1 ]
