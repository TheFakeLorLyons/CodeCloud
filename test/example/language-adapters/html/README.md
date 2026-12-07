# Noclip in the browser

The HTML example: a page that draws a level of the Backrooms from a seed and
plays it from the keyboard, printing the same levels and escapes as the
command-line examples beside it.

- `index.html` loads its styles and scripts every way a page can: a preload,
  style sheets with and without a media query, a module preload, an import
  map, a deferred classic script, and an inline module script.
- `notes.html` holds the field notes, linked from the footer and shown in an
  inline frame.
- `scripts/backrooms.js` generates levels and plays escapes; `scripts/page.js`
  defines the `<backrooms-level>` element; `scripts/lights.js` makes the lights
  flicker.
- `styles/page.css` styles both pages; `styles/print.css` imports it into a
  layer and hides everything except the map.

Module scripts do not load from `file://` addresses, so serve the folder:

```sh
python3 -m http.server --bind 127.0.0.1 --directory test/example/language-adapters/html 8000
```

Then open `http://127.0.0.1:8000/index.html?seed=7`. The form changes the seed,
size, and level; letters other than w a s d x do nothing, and Stop walking ends
the escape the way the end of input ends the command-line one.
