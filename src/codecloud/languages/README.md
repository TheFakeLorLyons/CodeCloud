# The parts of a language

A language CodeCloud reads in depth has a part in each of these namespaces. The view loads the catalog and the lexicons alone, so the adapters stay out of the webview, and tests hold the parts together.

| Part | Where | Holds |
| --- | --- | --- |
| Catalog entry | `codecloud.languages.catalog` | How its files are known, by extension, file name, or shebang; its words, cycle rule, and project markers; `:analyzed? true` once an adapter reads it; and any of `:family`, the language whose colors it shows in, `:loading`, the language whose module loading it shares, `:qualified-names?` for names written with their namespace, and `:lisp?` for code written as nested lists |
| Lexicon | `by-language` in `codecloud.languages.lexicons` | The words and patterns its pages are colored by |
| Adapter | A namespace here, named in `adapters` in `codecloud.languages` | Its reader, from a file's text to `codecloud.model.facts`, and the `:resolvers` its imports name |
| Resolver | `resolver-targets` in `codecloud.model.resolution` | For each resolver, where an import of that kind leads |
| Example | `test/example/language-adapters` | A program in the language, which the `language-adapters` job runs and reads |

Clojure's adapter is `codecloud.languages.clojure`, over the forms `codecloud.model.parse` reads. Its imports alone name `:java-class`, for the Java classes a namespace imports.

`test/codecloud/languages_test.cljc` checks that the adapters match the catalog's `:analyzed?` flags, that every analyzed language has a lexicon, and that every resolver an adapter names is one resolution knows; a resolver resolution does not know throws. The goldens of the `language-adapters` job record what each adapter reads from its example.
