# Evaluate Mathematical Expression

# A 2nd kyu problem posed by codewars.com:
# https://www.codewars.com/kata/52a78825cdfc2cfc87000005

# Given a mathematical expression as a string, return the result as a number.
# You need to support the following mathematical operators:
#     Multiplication *
#     Division / (as floating point division)
#     Addition +
#     Subtraction -
# Operators are evaluated from left-to-right, and * and / must be evaluated before + and -.
# Multiple levels of nested parentheses should be supported, e.g., (2 / (2 + 3.33) * 4) - -6

{ expect } = require('chai')

tests = [
  ['1+1', 2]
  ['1 - 1', 0]
  ['1* 1', 1]
  ['1 /1', 1]
  ['-123', -123]
  ['123', 123]
  ['2 /2+3 * 4.75- -6', 21.25]
  ['12* 123', 1476]
  ['2 / (2 + 3) * 4.33 - -6', 7.732]
]

describe 'calc', ->
  tests.forEach (m) ->
    it "should evaluate #{m}", ->
      x = calc(m[0])
      y = m[1]
      expect(x).to.equal y, "Expected: '#{m[0]}' to be #{y} but got #{x}"

calc = (expr) ->
  evalExpression tokenise(expr)

# Tokenisation functions

isNumericChar = (c) -> /\d|\./.test(c)
isSpaceChar = (c) -> /\s/.test(c)

tokenise = (input) ->
  tokens = []
  i = 0
  while i < input.length
    c = input[i]
    if isSpaceChar(c)
      i++
    else if isNumericChar(c)
      [token, j] = tokeniseNumeric(input, i)
      tokens.push token
      i = j
    else
      tokens.push c
      i++
  tokens

tokeniseNumeric = (input, start) ->
  i = start
  while isNumericChar(input[i])
    i++
  num = parseFloat input.slice(start, i)
  [num, i]

# Expression evaluation

evalExpression = (tokens) ->
  [result, remainder] = evalNextExpression(tokens)
  if remainder.length > 0
    throw new Error "Trailing tokens: #{JSON.stringify(remainder)}"
  result

evalNextExpression = (tokens) ->
  [accumulator, remainder] = evalNextTerm(tokens)
  nextIsAddSub = -> remainder[0] is '+' or remainder[0] is '-'
  
  while nextIsAddSub()
    op = remainder[0]
    throw new Error() unless typeof op is 'string'
    remainder = remainder.slice(1)
    [term, r] = evalNextTerm(remainder)
    remainder = r
    accumulator = combineTerms(accumulator, op, term)

  [accumulator, remainder]

combineTerms = (x, op, y) ->
  switch op
    when '+' then x + y
    when '-' then x - y
    else throw new Error "Invalid operator: #{op}"

evalNextTerm = (tokens) ->
  [accumulator, remainder] = evalNextFactor(tokens)
  nextIsMulDiv = -> remainder[0] is '*' or remainder[0] is '/'
  
  while nextIsMulDiv()
    op = remainder[0]
    throw new Error() unless typeof op is 'string'
    remainder = remainder.slice(1)
    [factor, r] = evalNextFactor(remainder)
    remainder = r
    accumulator = combineFactors(accumulator, op, factor)

  [accumulator, remainder]

combineFactors = (x, op, y) ->
  switch op
    when '*' then x * y
    when '/' then x / y
    else throw new Error "Invalid operator: #{op}"

evalNextFactor = (tokens) ->
  token = tokens[0]

  if typeof token is 'number'
    return [token, tokens.slice(1)]
  
  if token is '-'
    [n, remainder] = evalNextFactor(tokens.slice(1))
    return [-n, remainder]
  
  if token is '('
    [n, remainder] = evalNextExpression(tokens.slice(1))
    throw new Error "Unmatched parentheses" unless remainder[0] is ')'
    return [n, remainder.slice(1)]

  throw new Error "Invalid next factor: #{JSON.stringify(tokens)}"
