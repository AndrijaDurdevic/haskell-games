import Graphics.Gloss
import System.Random
import Graphics.Gloss.Interface.IO.Game
import Data.List
import Data.Char

-- Variables
gridHeight :: Int
gridHeight = 10

gridWidth :: Int
gridWidth = 15

numOfBombs :: Int
numOfBombs = 20

cellSize :: Float
cellSize = 50

-- Create the main function to run the program
main :: IO ()
main =  do
    gen <- getStdGen
    let bombCoords = plantBombs numOfBombs gen
    play window background fps (initialState gen) render handleKeys update

----------------------------------------------------------------
window :: Display
window = InWindow "Minesweeper Grid" (windowWidth, windowHeight) (100, 100)

windowHeight :: Int
windowHeight = gridHeight * round cellSize

windowWidth :: Int
windowWidth = gridWidth * round cellSize

background :: Color
background = white

fps :: Int
fps = 10

----------------------------------------------------------------
data Minesweeper = Game {
  field :: [[Char]],
  revealedField :: [[Bool]],
  flaggedField :: [[Bool]],
  frameCounter :: Int,
  generator :: StdGen,
  selectedCell :: Maybe (Int, Int),
  flaggedCell :: Maybe (Int, Int)
}

initialState :: StdGen -> Minesweeper
initialState gen = Game {
  frameCounter = 1,
  generator = gen,
  revealedField = hideField,
  flaggedField = hideField,
  field = addNumbersToField (makeField gridWidth gridHeight numOfBombs gen),
  selectedCell = Nothing,
  flaggedCell = Nothing
}

render :: Minesweeper -> Picture
render game = drawGrid (flagOfWar ( fogOfWar (field game) (revealedField game)) (flaggedField game))

-- Function that hides the values that are not yet revealed
fogOfWar :: [[Char]] -> [[Bool]] -> [[Char]]
fogOfWar field revealedField = [ [ if ((revealedField !! r) !! c) == False then '#' else ((field !! r) !! c)
        | c <- [0..gridWidth-1] ]
        | r <- [0..gridHeight-1] ]

-- Function that flaggs the values that are flagged
flagOfWar :: [[Char]] -> [[Bool]] -> [[Char]]
flagOfWar field flaggedField = [ [ if ((flaggedField !! r) !! c) == True then 'F' else ((field !! r) !! c)
        | c <- [0..gridWidth-1] ]
        | r <- [0..gridHeight-1] ]

-- Function to draw the entire grid
drawGrid :: [[Char]] -> Picture
drawGrid grid = pictures [translate x y (drawCell value) 
                           | (row, r) <- zip grid [0..], 
                             (value, c) <- zip row [0..], 
                             let x = fromIntegral c * cellSize - gridOffsetWidth,
                             let y = fromIntegral r * cellSize - gridOffsetHeight]
  where
    gridOffsetHeight = fromIntegral (gridHeight - 1) * cellSize / 2
    gridOffsetWidth = fromIntegral (gridWidth - 1) * cellSize / 2

-- Function to draw a single cell
drawCell :: Char -> Picture
drawCell value = pictures [rectangleWire cellSize cellSize, translate (-10) (-10) (scale 0.1 0.1 (text [value]))]

-- Function to get the list of adjacent cells
adjacentCells :: (Int, Int) -> [(Int, Int)]
adjacentCells (x, y) =
  [ (x-1, y-1), (x, y-1), (x+1, y-1)
  , (x-1, y),           (x+1, y)
  , (x-1, y+1), (x, y+1), (x+1, y+1)
  ]

-- Function to reveal empty cells and their adjacents
revealEmptyCell :: [[Bool]] -> [[Char]] -> (Int, Int) -> [[Bool]]
revealEmptyCell revealedField field (x, y)
  | not (inBounds (x, y)) = revealedField -- Out of bounds check
  | revealedField !! y !! x = revealedField -- Already revealed check
  | field !! y !! x /= ' ' = revealCell revealedField (x, y) -- Non-empty cell, reveal and stop
  | otherwise = foldl revealAndRecurse newField (adjacentCells (x, y))
  where
    newField = revealCell revealedField (x, y)
    revealAndRecurse acc (adjX, adjY)
      | inBounds (adjX, adjY) && not (acc !! adjY !! adjX) =
          if field !! adjY !! adjX == ' '
          then revealEmptyCell acc field (adjX, adjY) -- Recursively reveal if the adjacent cell is empty
          else revealCell acc (adjX, adjY) -- Otherwise, just reveal the cell
      | otherwise = acc -- Ignore out of bounds or already revealed cells

-- Function to check if a cell is within bounds
inBounds :: (Int, Int) -> Bool
inBounds (x, y) =
  y >= 0 && y < gridHeight && x >= 0 && x < gridWidth

-- Function to reveal a cell in the revealedField
revealCell :: [[Bool]] -> (Int, Int) -> [[Bool]]
revealCell revealedField (a, b) =
  [ [ if (a == col && b == row)
        then True
        else ((revealedField !! row) !! col)
    | col <- [0..gridWidth-1] ]
  | row <- [0..gridHeight-1] ]

-- Function to reveal a cell in the revealedField
flagCell :: [[Bool]] -> [[Bool]] -> (Int, Int) -> [[Bool]]
flagCell revealedField flaggedField (a, b) =
  [ [ if (a == col && b == row && not ((revealedField !! b) !! a))
        then not ((flaggedField !! b) !! a)
      else ((flaggedField !! row) !! col)
    | col <- [0..gridWidth-1] ]
  | row <- [0..gridHeight-1] ]

-- Function to count the number of True values in revealedField
countHiddenCells :: [[Bool]] -> Int
countHiddenCells revealedField = (gridHeight * gridWidth) - sum (map (length . filter id) revealedField)

-- Function to update the field to change 'X' to 'W'
updateFieldForVictory :: [[Char]] -> [[Char]]
updateFieldForVictory field =
  [ [ if cell == 'X' then 'W' else ' ' | cell <- row ] | row <- field ]

-- Victory check function
victoryCheck :: Minesweeper -> Minesweeper
victoryCheck game =
  if countHiddenCells (revealedField game) == numOfBombs
    then game { field = updateFieldForVictory (field game),
              revealedField = showField,
              flaggedField = hideField }
    else game

update :: Float -> Minesweeper -> Minesweeper
update x game = victoryCheck (update2 x game)

update2 :: Float -> Minesweeper -> Minesweeper
update2 _ game =
  case (selectedCell game) of
    Just (row, col) ->
      if (flaggedField game !! col !! row) then
          game{ selectedCell = Nothing}
      else
          if (field game !! col !! row == 'X') then
              game { revealedField = showField,
                     selectedCell = Nothing}
          else if (field game !! col !! row == ' ') then
            (update3 game { revealedField = revealEmptyCell (revealedField game) (field game) (row, col),
              selectedCell = Nothing}) 
          else
            (update3 game { revealedField = revealCell (revealedField game) (row, col),
                            selectedCell = Nothing})
    Nothing -> (update3 game)  -- No cell selected, no change

update3 :: Minesweeper -> Minesweeper
update3 game =
  case (flaggedCell game) of
    Just (row, col) ->
      game { flaggedField = flagCell (revealedField game)(flaggedField game)(row, col),
            flaggedCell = Nothing}
    Nothing -> game  -- No cell selected, no change

-- Function to generate a random pair (Int, Int)
randomPair :: StdGen -> ((Int, Int), StdGen)
randomPair gen = ((x, y), gen2)
  where
    (x, gen1) = randomR (0, gridWidth-1) gen
    (y, gen2) = randomR (0, gridHeight-1) gen1

-- Function to plant bombs
plantBombs :: Int -> StdGen -> [(Int, Int)]
plantBombs numOfBombs gen = take numOfBombs bombList
  where
    bombList = nub $ map fst $ iterate (randomPair . snd) (randomPair gen) --mozda onemogucit clustere bomba (bilo bi lijepo)

--Function that makes a bool array with all false values
hideField :: [[Bool]]
hideField = [ [ False | c <- [0..gridWidth-1] ] | r <- [0..gridHeight-1] ]

--function that makes a bool array with all true values
showField :: [[Bool]]
showField = [ [ True | c <- [0..gridWidth-1] ] | r <- [0..gridHeight-1] ]

-- Function to construct a field with bombs ('X') and blanks (' ')
makeField :: Int -> Int -> Int -> StdGen -> [[Char]]
makeField gridWidth gridHeight numOfBombs gen =
    [ [ if (c, r) `elem` bombCoords then 'X' else ' '
      | c <- [0..gridWidth-1] ]
    | r <- [0..gridHeight-1] ]
  where
    bombCoords = plantBombs numOfBombs gen

--Function that for every ' ' on map counts num of 'X' surrounding it
countNeighborBombs :: (Int, Int) -> [[Char]] -> Int
countNeighborBombs (i, j) field = length [(a,b) 
                | a <- [i-1..i+1], b <- [j-1..j+1]
                , a >= 0, b >= 0, a < gridWidth, b < gridHeight --to je da se pokriju rubni slucajevi
                , (field !! b) !! a == 'X'
                ]

--Function to switch '0' back to ' '
zeroToBlank :: Char -> Char
zeroToBlank a = if a == '0' then ' ' else a

-- Function that adds appropriate numbers to map
addNumbersToField :: [[Char]] -> [[Char]]
addNumbersToField field = 
        [ [ if (field !! r) !! c == ' ' then zeroToBlank (intToDigit (countNeighborBombs (c,r) field)) else (field !! r) !! c --mogao sam staviti 'X' ( nema druge ?)
        | c <- [0..gridWidth-1] ]
        | r <- [0..gridHeight-1] ]

----------------------------------------------------------------
-- Event handling
handleKeys :: Event -> Minesweeper -> Minesweeper
handleKeys (EventKey key Up _ mousePos) game = 
    if not (inBounds (screenToGrid mousePos)) then game else
    case key of
        MouseButton LeftButton -> game { selectedCell = Just (screenToGrid mousePos) }
        MouseButton RightButton -> game { flaggedCell = Just (screenToGrid mousePos) }
        -- it's easy to confuse left and right buttons on the touchpad of my device so i added this spacebar option
        SpecialKey KeySpace -> game { flaggedCell = Just (screenToGrid mousePos) }
        _ -> game
handleKeys _ game = game


-- Convert screen coordinates to grid coordinates
screenToGrid :: (Float, Float) -> (Int, Int)
screenToGrid (y, x) = (floor ((y + gridOffsetHeight) / cellSize) + 3, floor ((x + gridOffsetWidth) / cellSize) - 2)
  where
    gridOffsetHeight = fromIntegral (gridHeight - 1) * cellSize / 2
    gridOffsetWidth = fromIntegral (gridWidth - 1) * cellSize / 2

