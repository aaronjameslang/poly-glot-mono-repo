import { describe, expect, test } from "bun:test";
import { solvePuzzle } from "./src/solvePuzzle";

// Helper function to compare arrays
function assertArraysEqual(expected: number[][], actual: number[][]) {
  expect(actual.length).toBe(expected.length);
  for (let i = 0; i < expected.length; i++) {
    expect(actual[i]).toEqual(expected[i]);
  }
}

describe("Skyscrapers", () => {
  test("can solve 4x4 puzzle 1", () => {
    const clues = [2, 2, 1, 3, 2, 2, 3, 1, 1, 2, 2, 3, 3, 2, 1, 3];
    const expected = [
      [1, 3, 4, 2],
      [4, 2, 1, 3],
      [3, 4, 2, 1],
      [2, 1, 3, 4],
    ];
    const actual = solvePuzzle(clues);
    assertArraysEqual(expected, actual);
  });

  test("can solve 4x4 puzzle 2", () => {
    const clues = [0, 0, 1, 2, 0, 2, 0, 0, 0, 3, 0, 0, 0, 1, 0, 0];
    const expected = [
      [2, 1, 4, 3],
      [3, 4, 1, 2],
      [4, 2, 3, 1],
      [1, 3, 2, 4],
    ];
    const actual = solvePuzzle(clues);
    assertArraysEqual(expected, actual);
  });
});
