export class Cell {
  readonly bits: boolean[];

  constructor(n: number, bits?: boolean[]) {
    this.bits = bits ?? Array.from({ length: n }, () => true);
  }

  clone(): Cell {
    return new Cell(this.bits.length, this.bits.slice(0));
  }

  eliminate(value: number) {
    const prev = this.bits[value - 1];
    this.bits[value - 1] = false;
    return prev;
  }

  is(value: number): boolean {
    return this.uncertainty() == 0 && this.maybe(value);
  }

  isCertain(): boolean {
    return this.value !== undefined;
  }

  maybe(value: number): boolean {
    return this.bits[value - 1];
  }

  set(value: number) {
    for (let i = 0; i < this.bits.length; i += 1) {
      this.bits[i] = i + 1 === value;
    }
  }

  toString(): string {
    if (this.uncertainty()) return "_";
    const i = this.bits.findIndex((x) => x) + 1;
    return i.toString();
  }

  uncertainty(): number {
    return this.bits.filter(Boolean).length - 1;
  }

  get value() {
    let v = undefined;
    for (let i = 0; i < this.bits.length; i += 1) {
      if (this.bits[i]) {
        if (v !== undefined) {
          return undefined;
        }
        v = i + 1;
      }
    }
    return v;
  }
}
