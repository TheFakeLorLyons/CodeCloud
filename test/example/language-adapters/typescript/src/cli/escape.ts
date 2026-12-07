// Plays a level: node --experimental-transform-types src/cli/escape.ts --seed 7 --moves ddssa

import process from "node:process";
import { text } from "node:stream/consumers";
import { Escape } from "../game.ts";
import { print, requestFrom, statusOf } from "./options.ts";

process.exitCode = await statusOf(async () => {
  const request = requestFrom("escape", process.argv.slice(2));
  if (request.kind === "help") return print(request.text);
  const escape = new Escape(request.level);
  print(request.level.banner, ...escape.draw());
  for (const line of escape.play(request.moves ?? (await text(process.stdin)))) print(line);
  print(...escape.draw());
});
