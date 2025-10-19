import { formatPuzzle } from "./format";
import { Puzzle } from "./Puzzle";

export function solvePuzzle(clues: number[]): Puzzle {
  let puzzle = new Puzzle(clues);
  const str = formatPuzzle(puzzle);
  console.log(str);
  let grace = 10;
  while (true) {
    console.log("");
    const next = step(puzzle);
    if (!next) {
      grace -= 1;
      console.log("No progress made, grace left:", grace);
      if (grace <= 0) {
        break;
      }
      continue;
    }
    grace = 10;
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
      } else if (clueForwards != undefined) {
        line.cell(0).eliminate(n);
      }
      if (clueBackwards == 1) {
        const cell = line.cell(-1);
        if (!cell.isCertain()) {
          cell.set(n);
          // console.log(`Set cell (${x}, ${y}) to ${n}, facing ${facing}`);
          exitCode = true;
          return puzzle;
        }
      } else if (clueBackwards != undefined) {
        line.cell(-1).eliminate(n);
      }

      if (line.cell(0).is(n) && clueBackwards == 2) {
        const cell = line.cell(-1);
        if (!cell.isCertain()) {
          cell.set(n - 1);
          // console.log(`Set cell (${x}, ${y}) to ${n - 1}`);
          exitCode = true;
          return puzzle;
        }
      }
      if (line.cell(-1).is(n) && clueForwards == 2) {
        const cell = line.cell(0);
        if (!cell.isCertain()) {
          cell.set(n - 1);
          // console.log(`Set cell (${x}, ${y}) to ${n - 1}`);
          exitCode = true;
          return puzzle;
        }
      }

      if (
        clueForwards &&
        clueBackwards &&
        clueForwards + clueBackwards == n + 1
      ) {
        const cell = line.cell(clueForwards - 1);
        if (!cell.isCertain()) {
          cell.set(n);
          // console.log(`Set cell (${x}, ${y}) to ${n}, facing ${facing}`);
          exitCode = true;
          return puzzle;
        }
        1;
      }

      for (let h = 1; h <= n; h += 1) {
        const cells = line.cells.filter((c) => c.maybe(h));
        if (cells.length == 1) {
          const cell = cells[0];
          if (!cell.isCertain()) {
            cell.set(h);
            // console.log(`Set cell (${x}, ${y}) to ${h}`);
            exitCode = true;
            return puzzle;
          }
        }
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

  for (let y = 0; y < n; y += 1) {
    for (let x = 0; x < n; x += 1) {
      cursor.at(x, y);
      const { col, row } = cursor;
      const cell = cursor.cell();
      if (cell.isCertain()) {
        continue;
      }
      for (const value of col.values()) {
        cell.eliminate(value);
      }
      for (const value of row.values()) {
        cell.eliminate(value);
      }
      if (cell.isCertain()) {
        exitCode = true;
        return puzzle;
      }
    }
  }
  return undefined;
}
