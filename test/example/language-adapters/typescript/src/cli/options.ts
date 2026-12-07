// What both commands take on the command line.

import { parseArgs, type ParseArgsConfig } from "node:util";
import { Level } from "../level.ts";
import { epilog } from "../notes.ts";
import { LevelNumber } from "../themes.ts";

export type Command = "noclip" | "escape";

export type Request =
  | { readonly kind: "help"; readonly text: string }
  | { readonly kind: "play"; readonly level: Level; readonly moves: string | undefined };

const OPTIONS = {
  seed: { type: "string", default: "0" },
  width: { type: "string", default: "8" },
  height: { type: "string", default: "5" },
  level: { type: "string", default: "0" },
  moves: { type: "string" },
  help: { type: "boolean", short: "h", default: false },
} as const satisfies NonNullable<ParseArgsConfig["options"]>;

// The whole numbers each numeric option takes, low and high inclusive.
const BOUNDS = {
  seed: [0, 0xffff_ffff],
  width: [1, 1000],
  height: [1, 1000],
  level: [LevelNumber.Lobby, LevelNumber.PipeDreams],
} as const satisfies Record<string, readonly [number, number]>;

type NumericOption = keyof typeof BOUNDS;

export class UsageError extends Error {
  override name = "UsageError";
}

function wholeNumber(name: NumericOption, text: string | undefined): number {
  const [low, high] = BOUNDS[name];
  const number = text !== undefined && /^\d+$/.test(text) ? Number(text) : Number.NaN;
  if (number >= low && number <= high) return number;
  throw new UsageError(`--${name} takes a whole number from ${low} to ${high}`);
}

function parse(argv: string[]) {
  try {
    return parseArgs({ args: argv, options: OPTIONS, strict: true }).values;
  } catch (error) {
    if (error instanceof TypeError && "code" in error && String(error.code).startsWith("ERR_PARSE_ARGS")) {
      throw new UsageError(error.message, { cause: error });
    }
    throw error;
  }
}

export function requestFrom(command: Command, argv: string[]): Request {
  const values = parse(argv);
  if (values.help) {
    const usage = `usage: ${command} [--seed N] [--width W] [--height H] [--level 0|1|2]`;
    return { kind: "help", text: `${usage}${command === "escape" ? " [--moves wasdx]" : ""}\n\n${epilog()}` };
  }
  if (command === "noclip" && values.moves !== undefined) throw new UsageError("unknown option --moves");
  const [seed, width, height, number] = (Object.keys(BOUNDS) as NumericOption[]).map((name) =>
    wholeNumber(name, values[name]),
  ) as [number, number, number, number];
  return { kind: "play", level: Level.generate(seed, width, height, { number }), moves: values.moves };
}

// The exit status of a command: 2 after a usage error, which it reports.
export async function statusOf(command: () => void | Promise<void>): Promise<number> {
  try {
    await command();
    return 0;
  } catch (error) {
    if (!(error instanceof UsageError)) throw error;
    console.error(error.message);
    return 2;
  }
}

export const print = (...lines: readonly string[]): void => console.log(lines.join("\n"));
