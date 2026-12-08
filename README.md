# Othello in CLIPS

A text-based Othello (Reversi) game on an 8x8 board, written as an expert system in **CLIPS**. You play against a simple AI opponent from the console.

## Features

- 8x8 board drawn in the terminal
- Human vs. AI: choose your color (black or white) at the start
- Automatic detection of valid moves in all 8 directions
- Discs are flipped automatically after every move
- Piece count kept for each player
- Turn skipping when a player has no valid moves
- End-of-game detection with the winner (or a draw)

## Requirements

- [CLIPS](https://www.clipsrules.net/) 6.3 or later

## How to run

1. Open CLIPS in the folder that contains the source file.
2. Load and start the game:

```clips
(load "othello.clp")
(reset)
(assert (iniciar-juego))
(run)
```

3. Answer the setup questions:
   - Your color: `b` (white) or `n` (black). Black always moves first.
   - Search depth for the AI (a number, e.g. `3`).

## How to play

- On your turn, type the **row** and then the **column** (1–8) where you want to place a disc.
- A move is valid only if it flips at least one of the opponent's discs.
- If you enter an invalid move, the game asks again.
- The board is printed after every move:
  - `_N_` = black disc
  - `_B_` = white disc
  - `___` = empty square

## Project structure

| Part | Description |
|------|-------------|
| Templates | `casilla` (square), `game-state`, `turno-actual`, `movimiento-valido`, `direccion`, `IA` |
| Functions | `mostrarTablero` (prints the board), `es-valido-movimiento` (checks a direction), `cambiar-fichas-direcciones` (flips discs) |
| Setup rules | Create the board, place the 4 starting discs and the 8 directions |
| Move rules | Find valid moves for each color and apply the chosen move |
| Game-over rules | Skip a turn when no moves exist; end the game when neither player can move |
| User interface | Ask the human for moves; the AI picks a move on its turn |

## Notes

- The AI currently plays the first valid move it finds. The search depth is stored but not yet used, so a minimax search could be added as a next step.
- Text in the code and in the console is in Spanish.
