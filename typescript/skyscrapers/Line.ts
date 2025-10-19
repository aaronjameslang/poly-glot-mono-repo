import { Cell } from "./Cell";
import { Clue } from "./Clue";
import { Cursor } from "./Cursor";
import { isNotNullish } from "./isNotNullish";
import { Validity } from "./Validity";

export const ORIENTATIONS = ["col", "row"] as const;

export type Orientation = (typeof ORIENTATIONS)[number];

export class Line {
  readonly cursor: Cursor;
  readonly orientation: Orientation;

  constructor(cursor: Cursor, orientation: Orientation) {
    this.cursor = cursor;
    this.orientation = orientation;
  }

  get cells(): Cell[] {
    const { x, y, n } = this.cursor;
    const cells: Cell[] = [];
    if (this.orientation === "row") {
      for (let i = 0; i < n; i += 1) {
        cells.push(this.cursor.puzzle.cell(i, y));
      }
    } else {
      for (let i = 0; i < n; i += 1) {
        cells.push(this.cursor.puzzle.cell(x, i));
      }
    }
    return cells;
  }

  cell(index: number): Cell {
    const { x, y, n } = this.cursor;
    index = (index + n) % n;
    if (this.orientation === "row") {
      return this.cursor.puzzle.cell(index, y);
    } else {
      return this.cursor.puzzle.cell(x, index);
    }
  }

  get clues(): [Clue, Clue] {
    const { x, y, X, Y, n } = this.cursor;
    const { clues } = this.cursor.puzzle;
    if (this.orientation === "col") {
      return [clues[n * 0 + x], clues[n * 2 + X]];
    } else {
      return [clues[n * 3 + Y], clues[n * 1 + y]];
    }
  }

  get coordinates(): [number, number][] {
    const { x, y, n } = this.cursor;
    const coordinates: [number, number][] = [];
    if (this.orientation === "row") {
      for (let i = 0; i < n; i += 1) {
        coordinates.push([i, y]);
      }
    } else {
      for (let i = 0; i < n; i += 1) {
        coordinates.push([x, i]);
      }
    }
    return coordinates;
  }

  countVisibleForwards(): number {
    const cells = [...this.cells];
    return countVisible(cells);
  }

  countVisibleBackwards(): number {
    const cells = [...this.cells].reverse();
    return countVisible(cells);
  }

  fill(values: number[]) {
    values = [...values];
    for (const cell of this.cells) {
      if (cell.isCertain()) continue;
      const value = values.shift();
      if (value == undefined) throw new Error("Not enough values to fill line");
      cell.set(value);
    }
  }

  hasDuplicates(): boolean {
    let count = 0;
    let values = new Set<number>();
    for (const cell of this.cells) {
      if (cell.value === undefined) {
        continue;
      }
      count += 1;
      values.add(cell.value);
    }
    const duplicates = count - values.size;
    return !!duplicates;
  }

  isValid(): Validity {
    if (this.hasDuplicates())
      return { valid: false, reason: "Duplicates found" };

    const [clueForwards, clueBackwards] = this.clues;
    const countForwards = this.countVisibleForwards();
    const countBackwards = this.countVisibleBackwards();

    if (this.uncertainty() === 0) {
      if (clueForwards && countForwards !== clueForwards)
        return {
          valid: false,
          reason: `Invalid clue forwards count:${countForwards} != clue:${clueForwards}`,
        };
      if (clueBackwards && countBackwards !== clueBackwards)
        return {
          valid: false,
          reason: `Invalid clue backwards count:${countBackwards} != clue:${clueBackwards}`,
        };
    }

    if (clueForwards && countForwards > clueForwards)
      return {
        valid: false,
        reason: `Invalid clue forwards count:${countForwards} > clue:${clueForwards}`,
      };
    if (clueBackwards && countBackwards > clueBackwards)
      return {
        valid: false,
        reason: `Invalid clue backwards count:${countBackwards} > clue:${clueBackwards}`,
      };

    return { valid: true };
  }

  options(): number[] {
    const range = Array.from({ length: this.cursor.n }, (_, i) => i + 1);
    const options = new Set<number>(range);
    for (const cell of this.cells) {
      if (cell.value !== undefined) {
        options.delete(cell.value);
      }
    }
    return Array.from(options);
  }

  toString(): string {
    const [cf, cb] = this.clues;
    const infix = this.cells.map((c) => c.toString()).join("|");
    return [cf, infix, cb].join("||");
  }

  values(): number[] {
    return this.cells.map((cell) => cell.value).filter(isNotNullish);
  }

  uncertainty(): number {
    const uncertainty = this.cells.filter((cell) => !cell.isCertain()).length;
    return uncertainty;
  }
}

function countVisible(cells: Cell[]): number {
  let tallest = 0;
  let count = 0;
  for (const cell of cells) {
    const value = cell.value;
    if (value === undefined) continue;
    if (value > tallest) {
      tallest = value;
      count += 1;
    }
  }

  return count;
}
