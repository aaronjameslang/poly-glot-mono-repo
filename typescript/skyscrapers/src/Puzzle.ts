import { Cell } from "./Cell";
import { Cursor } from "./Cursor";
import { Clue } from "./Clue";
import { Validity } from "./Validity";

export class Puzzle {
  readonly clues: readonly (number | undefined)[];
  private readonly grid: Cell[];
  readonly n: number;
  readonly cursor = new Cursor(this);

  constructor(clues: readonly Clue[], cells?: Cell[]) {
    const n = clues.length / 4;

    this.clues = Object.freeze(clues.map((c) => c || undefined));
    this.n = n;
    this.grid = cells
      ? cells
      : Array.from({ length: n * n }, () => new Cell(n));
  }

  cell(x: number, y: number): Cell {
    const { n } = this;
    const i = y * n + x;
    if (i < 0 || i >= this.grid.length)
      throw new Error(
        `Cell coordinates out of bounds: ` + JSON.stringify({ n, x, y, i })
      );
    const cell = this.grid[i];
    if (!cell)
      throw new Error(
        `Cell not initialised: ` + JSON.stringify({ n, x, y, i })
      );
    return cell;
  }

  certainty(): number {
    return this.grid.filter((c) => c.isCertain()).length / this.grid.length;
  }

  clone(): Puzzle {
    const clues = this.clues;
    const cells = this.grid.map((c) => c.clone());
    const clone = new Puzzle(clues, cells);
    clone.cursor.at(this.cursor.x, this.cursor.y);
    return clone;
  }

  isValid(): Validity {
    const cursor = new Cursor(this);
    for (let i = 0; i < this.n; i += 1) {
      let validity;
      const row = cursor.at(0, i).row;
      validity = row.isValid();
      if (!validity.valid)
        return { valid: false, reason: `Invalid row ${i}, ${validity.reason}` };

      const col = cursor.at(i, 0).col;
      validity = col.isValid();
      if (!validity.valid)
        return {
          valid: false,
          reason: `Invalid col ${i}, ${validity.reason}`,
        };
    }
    return { valid: true };
  }

  matrix(): (number | undefined)[][] {
    return this.matrixMap((c) => c.value);
  }

  matrixMap<T>(f: (cell: Cell) => T): T[][] {
    return Array.from({ length: this.n }, (_, i) => this.row(i).map(f));
  }

  row(y: number): Cell[] {
    const start = y * this.n;
    return this.grid.slice(start, start + this.n);
  }
}
