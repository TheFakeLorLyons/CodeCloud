# Noclip in TypeScript

Node 22.7 or later, which runs TypeScript itself with `--experimental-transform-types`.

```sh
node --experimental-transform-types src/cli/noclip.ts --seed 7
node --experimental-transform-types src/cli/escape.ts --seed 7 --moves ssdddwdsssdwddwwwaaaaas
npm install --no-save typescript @types/node && npx tsc -p .   # strict type checks
```

| File | Shows |
| --- | --- |
| `tsconfig.json` | Strict checks over Node's module resolution, with `.ts` extensions in imports |
| `src/types.ts` | Aliases, a labeled tuple, a const enum, interfaces, unions, a template literal type, a mapped type, and a type guard |
| `src/rng.ts` | A class implementing an interface, a generic method, and an assertion function |
| `src/maze.ts` | `as const satisfies`, a generic class with parameter properties, and a subclass of it |
| `src/themes.ts` | An enum keying a `Record`, and a namespace |
| `src/smiler.ts` | Overloads |
| `src/level.ts` | An abstract class, a private constructor, and `override` |
| `src/game.ts`, `src/notes.ts` | A generator method, `switch (true)`, and a type read from a constant |
| `src/cli/options.ts` | A discriminated union, an error class of its own, and `parseArgs` typed through `satisfies` |
| `src/cli/noclip.ts`, `src/cli/escape.ts` | Top-level `await` and a `switch` over the union's kinds |
