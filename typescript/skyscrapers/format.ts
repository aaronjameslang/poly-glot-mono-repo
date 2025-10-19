import { Puzzle } from "./Puzzle";

export function formatPuzzle(puzzle: Puzzle) {
  const clues = puzzle.clues;
  const cl = clues.length;
  const n = cl / 4;
  const rows = [];
  rows.push([undefined, ...clues.slice(0, n), undefined]);
  for (let i = 0; i < n; i += 1) {
    rows.push([
      clues[cl - i - 1],
      ...puzzle.row(i).map((c) => c.toString()),
      clues[i + n],
    ]);
  }
  rows.push([
    undefined,
    ...clues.slice(cl / 2, cl / 2 + n).reverse(),
    undefined,
  ]);
  return formatMatrix(rows);
}

export function formatMatrix(matrix: (string | number | undefined)[][]) {
  const n = matrix.length;
  const hr = Array.from({ length: n })
    .map((_) => "-")
    .join("+");
  return matrix.map(formatMatrixRow).join("\n" + hr + "\n");
}

function formatMatrixRow(row: (string | number | undefined)[]) {
  return row.map((x) => x ?? " ").join("|");
}
