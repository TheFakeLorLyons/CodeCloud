// Prints a level: node --experimental-transform-types src/cli/noclip.ts --seed 7

import process from "node:process";
import { print, requestFrom, statusOf } from "./options.ts";

process.exitCode = await statusOf(() => {
  const request = requestFrom("noclip", process.argv.slice(2));
  switch (request.kind) {
    case "help":
      return print(request.text);
    case "play": {
      const { level } = request;
      return print(level.banner, ...level.draw(), level.summary());
    }
  }
});
