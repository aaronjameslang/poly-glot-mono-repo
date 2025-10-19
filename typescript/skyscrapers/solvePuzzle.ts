import { formatPuzzle } from "./format";
import { Puzzle } from "./Puzzle";

export function solvePuzzle(clues: number[]): Puzzle {
  let puzzle = new Puzzle(clues);
  const str = formatPuzzle(puzzle);
  console.log(str);
  while (true) {
    console.log("");
    const next = step(puzzle);
    if (!next) break;
    puzzle = next;
    const str = formatPuzzle(puzzle);
    console.log("Step");
    console.log(str);
    const validity = puzzle.isValid();
    if (!validity.valid) {
      throw new Error("Puzzle is invalid: " + validity.reason);
    }
  }
  return puzzle;
}

function step(puzzle: Puzzle): Puzzle | undefined {
  const { cursor, n } = puzzle;
  let exitCode = false;

  for (let i = 0; i < n; i += 1) {
    const { col, row } = cursor.at(i, i);

    // run this for every line, not every cell
    for (const line of [col, row]) {
      const [clueForwards, clueBackwards] = line.clues;

      if (clueForwards == 1) {
        const cell = line.cell(0);
        if (!cell.isCertain()) {
          cell.set(n);
          // console.log(`Set cell (${x}, ${y}) to ${n}, facing ${facing}`);
          exitCode = true;
          return puzzle;
        }
        if (clueBackwards == 2) {
          const cell = line.cell(-1);
          if (!cell.isCertain()) {
            cell.set(n - 1);
            // console.log(`Set cell (${x}, ${y}) to ${n - 1}`);
            exitCode = true;
            return puzzle;
          }
        }
      } else {
        // TODO here you can rule out the tallest
      }
      if (clueBackwards == 1) {
        const cell = line.cell(-1);
        if (!cell.isCertain()) {
          cell.set(n);
          // console.log(`Set cell (${x}, ${y}) to ${n}, facing ${facing}`);
          exitCode = true;
          return puzzle;
        }
        if (clueForwards == 2) {
          const cell = line.cell(0);
          if (!cell.isCertain()) {
            cell.set(n - 1);
            // console.log(`Set cell (${x}, ${y}) to ${n - 1}`);
            exitCode = true;
            return puzzle;
          }
        }
      } else {
        // TODO here you can rule out the tallest
      }

      if (clueForwards + clueBackwards == n + 1) {
        const cell = line.cell(clueForwards - 1);
        if (!cell.isCertain()) {
          cell.set(n);
          // console.log(`Set cell (${x}, ${y}) to ${n}, facing ${facing}`);
          exitCode = true;
          return puzzle;
        }
        1;
      }
      if (line.uncertainty() == 1) {
        const options = line.options();
        if (options.length != 1) throw new Error("Unexpected options length");
        line.fill(options);
        return puzzle;
      }
      if (line.uncertainty() == 2) {
        const options = line.options();
        if (options.length != 2) throw new Error("Unexpected options length");
        const puzzleA = puzzle.clone();
        const lineA =
          line.orientation == "col" ? puzzleA.cursor.col : puzzleA.cursor.row;
        lineA.fill(options);
        const validityA = lineA.isValid();
        const puzzleB = puzzle.clone();
        const lineB =
          line.orientation == "col" ? puzzleB.cursor.col : puzzleB.cursor.row;
        lineB.fill(options.reverse());
        const validityB = lineB.isValid();
        if (!validityA.valid || !validityB.valid) {
          // console.log({ x, y, isValidA: validityA, isValidB: validityB });
          return validityA.valid ? puzzleA : puzzleB;
        }
      }
    }
  }
  return undefined;
}
