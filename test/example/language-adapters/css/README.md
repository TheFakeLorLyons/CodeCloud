# Noclip's look in CSS, SCSS, Sass, and Less

One stylesheet for a map of the Backrooms, written four ways: the palette, a theme for each of the three levels, the glyphs of the map, a flicker, and the dread that gathers while the pointer rests on a smiler. The three preprocessed flavors compile to the same rules.

```sh
sass --no-source-map scss/main.scss
sass --no-source-map sass/main.sass
lessc less/main.less
```

| Folder | Shows |
| --- | --- |
| `plain/` | A `@layer` statement, `@import` with `url()`, `layer()`, `supports()`, and a media query, `@property`, nesting, `:has()`, `@container`, `@supports`, and `@keyframes` |
| `scss/` | `@use` with a namespace and with `as *`, `@forward` through an `_index` partial, maps, `@each`, `@for`, `@if` and `@else`, mixins with `@content`, a function, a placeholder with `@extend`, interpolation, and arguments spread with `...` |
| `sass/` | The indented syntax, with the `=` and `+` shorthands for mixins |
| `less/` | `@import (reference)`, variables and maps, guarded recursive mixins, a detached rule set passed to a mixin, escaping, and interpolation in selectors and queries |
