# Noclip in JavaScript

Node 20 or later, with no packages.

```sh
node bin/noclip.mjs --seed 7
node bin/escape.mjs --seed 7 --moves ssdddwdsssdwddwwwaaaaas
```

| File | Shows |
| --- | --- |
| `package.json` | An ES module package with commands and a `#themes` subpath import |
| `bin/noclip.mjs`, `bin/escape.mjs` | Top-level `await`, a static import, and a dynamic one |
| `src/rng.js` | A private field and method, a computed getter, and a default export |
| `src/maze.js` | A static private field, a static block, frozen tables, and generators |
| `src/themes.cjs`, `src/level.js` | A CommonJS module, its exports written out in `module.exports`, that `createRequire` loads into an ES module |
| `src/game.js`, `src/smiler.js` | Class fields, one holding a function, a generator method, a destructured constant, and an exported arrow function |
| `src/usage.js` | A default export without a name |
| `src/notes.js` | A tagged template, `String.raw`, and a regular expression holding a comment opener |
| `src/cli.js` | `parseArgs`, an error class of its own, `for await` over standard input, and an import made only for `--help` |
| `src/index.js` | Every kind of re-export: `export *`, a namespace, a renamed default, and a renamed name |
