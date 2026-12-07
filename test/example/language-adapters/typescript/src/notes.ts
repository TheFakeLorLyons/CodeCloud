// Field notes left by earlier wanderers, shown under --help.

import { LevelNumber } from "./themes.ts";

interface Note {
  readonly level: LevelNumber;
  readonly title: string;
  readonly sentences: readonly string[];
}

const NOTES = [
  {
    level: LevelNumber.Lobby,
    title: "almond water",
    sentences: ["Drink it.", "It tastes of almonds, and the hum grows quieter for a while."],
  },
  {
    level: LevelNumber.PipeDreams,
    title: "exits",
    // Comment markers inside strings are only text: /* not a comment */ // nor this
    sentences: ["Some say the exit hums at another pitch.", "Others hear only `import`, /* walls */, and // more walls."],
  },
  {
    level: LevelNumber.HabitableZone,
    title: "smilers",
    sentences: ["Teeth and eyes in the dark.", "Walk away slowly; it moves on every second step."],
  },
] as const satisfies readonly Note[];

export type NoteTitle = (typeof NOTES)[number]["title"];

function wrap(text: string, width: number): string {
  const lines: string[] = [];
  for (const word of text.split(/\s+/)) {
    const last = lines.at(-1);
    if (last !== undefined && last.length + 1 + word.length <= width) lines[lines.length - 1] = `${last} ${word}`;
    else lines.push(word);
  }
  return lines.join("\n");
}

export function epilog(width = 72): string {
  return NOTES.toSorted((one, other) => one.title.localeCompare(other.title))
    .map(({ level, title, sentences }) => wrap(`[level ${level}] ${title}: ${sentences.join(" ")}`, width))
    .join("\n\n");
}
