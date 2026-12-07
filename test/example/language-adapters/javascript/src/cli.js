// The two commands: noclip prints a level, escape plays one.

import process from "node:process";
import { parseArgs } from "node:util";
import Level from "./level.js";
import { Escape } from "./game.js";

const OPTIONS = {
  seed: { type: "string", default: "0" },
  width: { type: "string", default: "8" },
  height: { type: "string", default: "5" },
  level: { type: "string", default: "0" },
  help: { type: "boolean", short: "h", default: false },
};

// The whole numbers each numeric option takes, low and high inclusive.
const BOUNDS = { seed: [0, 0xffffffff], width: [1, 1000], height: [1, 1000], level: [0, 2] };

class UsageError extends Error {
  name = "UsageError";
}

function wholeNumber(name, text) {
  const [low, high] = BOUNDS[name];
  const number = /^\d+$/.test(text) ? Number(text) : NaN;
  if (number >= low && number <= high) return number;
  throw new UsageError(`--${name} takes a whole number from ${low} to ${high}`);
}

function parse(argv, options) {
  try {
    return parseArgs({ args: argv, options, strict: true }).values;
  } catch (error) {
    throw error.code?.startsWith("ERR_PARSE_ARGS") ? new UsageError(error.message, { cause: error }) : error;
  }
}

async function levelFrom(command, argv, extra = {}) {
  const values = parse(argv, { ...OPTIONS, ...extra });
  if (values.help) {
    const { epilog } = await import("./notes.js");
    const usage = `usage: ${command} [--seed N] [--width W] [--height H] [--level 0|1|2]`;
    console.log(`${usage}${"moves" in extra ? " [--moves wasdx]" : ""}\n\n${epilog()}`);
    return [null, values];
  }
  const [seed, width, height, number] = Object.keys(BOUNDS).map((name) => wholeNumber(name, values[name]));
  return [Level.generate(seed, width, height, { number }), values];
}

// The exit status of a command: 2 after a usage error, which it reports.
async function statusOf(command) {
  try {
    return await command();
  } catch (error) {
    if (!(error instanceof UsageError)) throw error;
    console.error(error.message);
    return 2;
  }
}

const print = (...lines) => console.log(lines.join("\n"));

export async function noclipMain(argv = process.argv.slice(2)) {
  return statusOf(async () => {
    const [level] = await levelFrom("noclip", argv);
    if (level) print(level.banner, ...level.draw(), level.summary());
    return 0;
  });
}

async function readAll(stream) {
  let text = "";
  for await (const chunk of stream) text += chunk;
  return text;
}

export async function escapeMain(argv = process.argv.slice(2)) {
  return statusOf(async () => {
    const [level, { moves }] = await levelFrom("escape", argv, { moves: { type: "string" } });
    if (!level) return 0;
    const escape = new Escape(level);
    print(level.banner, ...escape.draw());
    for (const line of escape.play(moves ?? (await readAll(process.stdin)))) print(line);
    print(...escape.draw());
    return 0;
  });
}
