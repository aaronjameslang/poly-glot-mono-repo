class Tracker<T> {
  private value: T;
  private history: T[];

  constructor(initialValue: T) {
    this.value = initialValue;
    this.history = [initialValue];
  }

  getValue(): T {
    return this.value;
  }

  setValue(newValue: T): void {
    this.value = newValue;
    this.history.push(newValue);
  }

  getHistory(): T[] {
    return this.history;
  }

  map<U>(fn: (value: T) => U): Tracker<U> {
    const newValue = fn(this.value);
    return new Tracker<U>(newValue);
  }

  flatMap<U>(fn: (value: T) => Tracker<U>): Tracker<U> {
    const newTracker = fn(this.value);
    return newTracker;
  }
}

// Example usage:
const tracker = new Tracker<number>(5);
tracker.setValue(10);
tracker.setValue(15);

const newTracker = tracker.map((value) => value * 2);
console.log(newTracker.getValue());
