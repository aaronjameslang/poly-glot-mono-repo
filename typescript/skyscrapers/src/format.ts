import { Cell } from "./Cell";
import { Clue } from "./Clue";
import { Puzzle } from "./Puzzle";

export function formatPuzzle(puzzle: Puzzle) {
  const clues = puzzle.clues;
  const cl = clues.length;
  const n = cl / 4;
  const rows = [];
  rows.push([undefined, ...clues.slice(0, n), undefined]);
  for (let i = 0; i < n; i += 1) {
    rows.push([clues[cl - i - 1], ...puzzle.row(i), clues[i + n]]);
  }
  rows.push([
    undefined,
    ...clues.slice(cl / 2, cl / 2 + n).reverse(),
    undefined,
  ]);
  return formatMatrix(rows);
}

export function formatMatrix(matrix: (Cell | Clue)[][]) {
  const l = matrix.length;
  const hr = Array.from({ length: l })
    .map((_, i) => (i === 0 || i === l - 1 ? "----" : "----"))
    .join("+");
  return matrix.map(formatMatrixRow).join("\n" + hr + "\n");
}

function formatMatrixRow(row: (Cell | Clue)[]) {
  return row.map(formatMatrixElement).join("|");
}

function formatMatrixElement(c: Cell | Clue) {
  if (c === undefined) return "    ";
  if (typeof c === "number") return c.toString().padStart(4, " ");
  const isCertain = c.isCertain();
  return c.bits
    .map((b, i) => (!b ? "." : isCertain ? (i + 1).toString() : "_"))
    .join("");
}
