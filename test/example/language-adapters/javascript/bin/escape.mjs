#!/usr/bin/env node
// Plays a level: node bin/escape.mjs --seed 7 --moves ddssa
const { escapeMain } = await import("../src/cli.js");

process.exitCode = await escapeMain();
