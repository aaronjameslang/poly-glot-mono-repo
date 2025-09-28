import * as LC from "@codewars/lambda-calculus";
import fs from "fs";
import { assert } from "chai";

// Usage: `bun test *.test.js`

LC.configure({
  purity: "Let",
  numEncoding: "Scott",
  verbosity: "Concise",
});

const source = fs.readFileSync("./scott-numbers.lc", "utf8");
const { nil, one, two, id, inc, add, mul, pow } = LC.compile(source);

function unscott(x) {
  return x(0)((n) => n + 1);
}

describe("Scott Numbers", () => {
  it("nil", () => {
    assert.equal(unscott(nil), 0);
  });
  it("one", () => {
    assert.equal(unscott(one), 1);
  });
  it("two", () => {
    assert.equal(unscott(two), 2);
  });
  it("id", () => {
    assert.equal(unscott(id(0)), 0);
    assert.equal(unscott(id(1)), 1);
    assert.equal(unscott(id(2)), 2);
  });
  it("inc", () => {
    assert.equal(unscott(inc(0)), 1);
    assert.equal(unscott(inc(1)), 2);
    assert.equal(unscott(inc(2)), 3);
  });
  it("add", () => {
    assert.equal(unscott(add(0)(1)), 1);
    assert.equal(unscott(add(1)(0)), 1);
    assert.equal(unscott(add(1)(1)), 2);
    // assert.equal(unscott(add(1)(2)), 3);
    // assert.equal(unscott(add(7)(99)), 6);
    // assert.equal(unscott(add(0)(3)), 3);
    // assert.equal(unscott(add(0)(0)), 0);
  });
  // it("Multiplication", () => {
  //   assert.equal(unscott(mul(1)(2)), 2);
  //   assert.equal(unscott(mul(2)(4)), 8);
  //   assert.equal(unscott(mul(0)(3)), 0);
  //   assert.equal(unscott(mul(0)(0)), 0);
  // });
  // it.skip("Exponentiation", () => {
  //   assert.equal(unscott(pow(1)(1)), 1);
  //   assert.equal(unscott(pow(2)(1)), 2);
  //   assert.equal(unscott(pow(1)(2)), 1);
  //   assert.equal(unscott(pow(2)(4)), 16);
  //   assert.equal(unscott(pow(0)(3)), 0);
  //   assert.equal(unscott(pow(0)(0)), 1);
  // });
});
