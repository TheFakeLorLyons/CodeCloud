// The levels' looks, and the glyphs every level draws with.

import type { Glyph } from "./types.ts";

export enum LevelNumber {
  Lobby,
  HabitableZone,
  PipeDreams,
}

export interface Theme {
  readonly number: LevelNumber;
  readonly title: string;
  readonly wall: string;
  readonly floor: string;
  readonly sanity: number;
}

export const THEMES: Readonly<Record<LevelNumber, Theme>> = {
  [LevelNumber.Lobby]: { number: LevelNumber.Lobby, title: "The Lobby", wall: "#", floor: ".", sanity: 10 },
  [LevelNumber.HabitableZone]: { number: LevelNumber.HabitableZone, title: "Habitable Zone", wall: "%", floor: ",", sanity: 8 },
  [LevelNumber.PipeDreams]: { number: LevelNumber.PipeDreams, title: "Pipe Dreams", wall: "=", floor: ":", sanity: 6 },
};

export function numbered(number: number): Theme {
  if (!(number in LevelNumber)) throw new RangeError(`no level ${number} in these Backrooms`);
  return THEMES[number as LevelNumber];
}

export namespace Glyphs {
  export const player: Glyph = "@";
  export const smiler: Glyph = "S";
  export const exit: Glyph = "E";
  export const water: Glyph = "~";
}
