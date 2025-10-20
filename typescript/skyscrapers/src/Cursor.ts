import type { Cell } from "./Cell";
import { Line } from "./Line";
import type { Puzzle } from "./Puzzle";

export class Cursor {
  readonly puzzle: Puzzle;

  col = new Line(this, "col");
  row = new Line(this, "row");
  x = 0;
  y = 0;

  get X(): number {
    return this.n - 1 - this.x;
  }

  get Y(): number {
    return this.n - 1 - this.y;
  }

  get n(): number {
    return this.puzzle.n;
  }

  constructor(puzzle: Puzzle) {
    this.puzzle = puzzle;
  }

  at(x: number, y: number): this {
    this.x = x;
    this.y = y;
    return this;
  }

  cell(): Cell {
    return this.puzzle.cell(this.x, this.y);
  }
}
