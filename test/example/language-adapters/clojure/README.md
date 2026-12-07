# Noclip in Clojure

Portable `.cljc` namespaces that run on the JVM through the Clojure CLI and on Node through nbb, with one host namespace written twice.

```sh
clojure -M:noclip --seed 7
clojure -M:escape --seed 7 --moves ssdddwdsssdwddwwwaaaaas
npx nbb -cp src -m backrooms.noclip --seed 7
```

| File | Shows |
| --- | --- |
| `deps.edn` | Aliases for the two commands |
| `src/backrooms/rng.cljc` | Reader conditionals, a protocol, and a `deftype` over a volatile with a precondition |
| `src/backrooms/maze.cljc` | A record, transducers, `loop` and `recur`, and `cond->` |
| `src/backrooms/level.cljc` | Character literals, a multi-arity function, and nested destructuring |
| `src/backrooms/game.cljc` | A multimethod, and a `reduce` that stops with `reduced` |
| `src/backrooms/notes.cljc` | A macro that defines functions, `defonce`, a dynamic var with `binding`, and a `comment` holding a discarded form |
| `src/backrooms/host.clj`, `host.cljs` | One namespace written for each host |
| `src/backrooms/cli.cljc` | `case` with grouped constants, `ex-info`, and a `try` whose `catch` names each host's class |
| `src/backrooms/noclip.cljc`, `escape.cljc` | The `-main` functions |
