// The shapes every part of a level shares.

export type Cell = number;

export type Point = readonly [x: number, y: number];

export const enum Side {
  North = 1,
  East = 2,
  South = 4,
  West = 8,
}

export interface Step {
  readonly side: Side;
  readonly dx: -1 | 0 | 1;
  readonly dy: -1 | 0 | 1;
  readonly opposite: Side;
}

export type Glyph = "@" | "S" | "E" | "~";

export type Move = "w" | "a" | "s" | "d" | "x";

export type Outcome = `${"escaped" | "caught" | "lost"} on turn ${number}`;

export interface Random {
  next(): number;
  below(bound: number): number;
  choice<T>(options: readonly T[]): T;
}

export type Placed<Thing extends string> = { readonly [Key in Thing]: Cell | null };

export type Snapshot = Placed<"player" | "smiler"> & { water: ReadonlySet<Cell> };

export function isMove(text: string): text is Move {
  return text.length === 1 && "wasdx".includes(text);
}
