import { Puzzle } from "../Puzzle";
import { Strategy } from "./Strategy";

export const eliminate: Strategy = (puzzle: Puzzle): Puzzle | undefined => {
  const { cursor, n } = puzzle;
  let progress = false;
  for (let y = 0; y < n; y += 1) {
    for (let x = 0; x < n; x += 1) {
      cursor.at(x, y);
      const cell = cursor.cell();
      if (cell.isCertain()) continue;
      const { col, row } = cursor;
      for (const value of col.values()) {
        const prev = cell.eliminate(value);
        progress = progress || prev;
      }
      for (const value of row.values()) {
        const prev = cell.eliminate(value);
        progress = progress || prev;
      }
    }
  }
  return progress ? puzzle : undefined;
};
