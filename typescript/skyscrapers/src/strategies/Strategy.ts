import { Puzzle } from "../Puzzle";

export type Strategy = (puzzle: Puzzle) => Puzzle | undefined;
