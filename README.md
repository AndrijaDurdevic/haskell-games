# Tetris and Minesweeper in Haskell (Gloss)

Two small games written in Haskell with the [Gloss](https://hackage.haskell.org/package/gloss) graphics
library, made as the project for the *Mathematical Logic in Computer Science* course
(*Matematička logika u računarstvu*) at the Faculty of Science, University of Zagreb (2024).

Each game is its own cabal project: [`tetris/`](tetris) and [`minesweeper/`](minesweeper).

## Tetris

<!-- TODO: GIF -->

- 10 × 20 grid, the seven standard tetrominoes, chosen at random
- The falling piece moves down one row every half second
- Move left/right, soft drop, rotate (rotation is blocked at walls, the floor and other blocks)
- Full rows are cleared and the blocks above them move down
- The game stops when the stack reaches the top of the grid

| Key | Action |
|---|---|
| `A` / `D` | Move left / right |
| `S` | Move down one row |
| `W` | Rotate |

## Minesweeper

<!-- TODO: GIF -->

- 15 × 10 grid with 20 randomly placed mines
- Numbers show how many mines touch a cell; revealing an empty cell also reveals the empty area around it
- Hitting a mine reveals the whole board; revealing every safe cell wins (mines are then shown as `W`)
- Cells are drawn as characters: `#` hidden, `F` flag, `X` mine, `1`–`8` mine count

| Input | Action |
|---|---|
| Left click | Reveal a cell |
| Right click or `Space` (with the mouse over a cell) | Place / remove a flag |

## Building

Requires GHC 8.8 (the cabal files pin `base` 4.13) and cabal-install. Gloss needs OpenGL and GLUT
(on Debian/Ubuntu: `sudo apt install freeglut3-dev`).

```sh
cd tetris        # or: cd minesweeper
cabal run
```

## Code overview

Each game is a single `Main.hs` built around Gloss's `play` loop: a game-state record, `render`,
`handleKeys` and `update`.

- **Tetris** (`tetris/Main.hs`) – the falling piece and the dropped blocks are lists of `(x, y)` cells.
  `move` drops the piece every 30 frames and locks it when it lands, `deleteRow` clears full rows,
  `spinLeft` rotates a piece around its second cell, and `possibleShapes` lists every shape in four
  orientations.
- **Minesweeper** (`minesweeper/app/Main.hs`) – the board is a `[[Char]]` (mines and mine counts) plus
  `[[Bool]]` grids for revealed and flagged cells. `plantBombs` places the mines from a random generator,
  `addNumbersToField` computes the counts, `revealEmptyCell` does the flood fill, and `fogOfWar` /
  `flagOfWar` build what is drawn.

## Known issues

Tetris:
- There is no score, no next-piece preview and no speed-up; when the game is over it simply stops,
  without a message.
- `A` and `D` only react during the second half of each fall step, and `A` has a short cooldown, so some
  key presses are ignored.
- Some pieces spawn partly above the visible grid, and before the first piece there is a short pause
  while an invisible placeholder piece falls.

Minesweeper:
- The mouse-to-cell conversion (`screenToGrid`) is tuned to the 15 × 10 grid and breaks if the grid
  size is changed.
- Flagged cells inside an area opened by the flood fill stay shown as `F`.
- The first click can hit a mine, there is no win/lose message and no restart (restart the program).

## Credits and licence

Both games are my own work; they use the [Gloss](https://hackage.haskell.org/package/gloss)
and [random](https://hackage.haskell.org/package/random) libraries.

Released under the [MIT licence](LICENSE).
