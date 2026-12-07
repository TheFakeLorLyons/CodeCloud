#!/usr/bin/env node
// Prints a level: node bin/noclip.mjs --seed 7 --width 8 --height 5 --level 0
import { noclipMain } from "../src/cli.js";

process.exitCode = await noclipMain();
