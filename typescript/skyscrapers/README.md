# Skyscrapers

In an n x n grid of squares you want to place a skyscraper in each square with only some clues:

- The height of the skyscrapers is between 1 and n
- No two skyscrapers in a row or column may have the same height
- A clue is the number of skyscrapers that you can see in a row or column from the outside
- Higher skyscrapers block the view of lower skyscrapers located behind them

Can you write a program that can solve this puzzle?

The clues are passed in as an array of 16 items, starting at the top left of
the grid an proceeding clockwise.

If no clue is available for a position, the value `0` will be passed instead.
