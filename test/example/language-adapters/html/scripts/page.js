// The page: reads a level's options from the address, draws the level in a
// <backrooms-level> element, and plays it from the keyboard. The bare
// "backrooms" specifier resolves through the page's import map.

import { Escape, Level, THEMES } from "backrooms";

// The whole numbers each option takes, low and high inclusive.
const BOUNDS = { seed: [0, 0xffffffff], width: [1, 1000], height: [1, 1000], level: [0, THEMES.length - 1] };
const DEFAULTS = { seed: "0", width: "8", height: "5", level: "0" };

export function optionsFrom(search) {
  const parameters = new URLSearchParams(search);
  return Object.fromEntries(
    Object.entries(BOUNDS).map(([name, [low, high]]) => {
      const text = parameters.get(name) ?? DEFAULTS[name];
      const number = /^\d+$/.test(text) ? Number(text) : Number.NaN;
      if (!(number >= low && number <= high)) throw new RangeError(`${name} takes a whole number from ${low} to ${high}`);
      return [name, number];
    }),
  );
}

class BackroomsLevel extends HTMLElement {
  #escape = null;
  #parts = {};
  #onKey = (event) => this.#key(event);

  connectedCallback() {
    for (const part of this.querySelectorAll("[data-part]")) this.#parts[part.dataset.part] = part;
    this.#parts.stop.addEventListener("click", () => this.#write(this.#escape?.stop() ?? []));
    document.addEventListener("keydown", this.#onKey);
  }

  disconnectedCallback() {
    document.removeEventListener("keydown", this.#onKey);
  }

  show({ seed, width, height, level: number }) {
    const level = Level.generate(seed, width, height, number);
    this.#escape = new Escape(level);
    this.dataset.level = number;
    this.#parts.banner.textContent = level.banner;
    this.#parts.summary.textContent = level.summary;
    this.#parts.map.textContent = level.draw().join("\n");
    this.#parts.log.replaceChildren();
    for (const [name, value] of Object.entries({ seed, width, height, level: number })) {
      document.forms.settings.elements[name].value = value;
    }
  }

  fail(message) {
    this.#parts.banner.textContent = "No such level";
    this.#parts.summary.textContent = message;
  }

  #key(event) {
    const typing = event.target.closest?.("input, select, textarea");
    if (typing || event.altKey || event.ctrlKey || event.metaKey || event.key.length !== 1) return;
    const lines = this.#escape?.take(event.key) ?? [];
    if (lines.length > 0) event.preventDefault();
    this.#write(lines);
  }

  #write(lines) {
    if (lines.length === 0) return;
    const template = document.getElementById("turn-line");
    for (const line of lines) {
      const item = template.content.firstElementChild.cloneNode(true);
      item.textContent = line;
      this.#parts.log.append(item);
    }
    this.#parts.map.textContent = this.#escape.draw().join("\n");
    if (this.#escape.ended) {
      this.#parts.ending.querySelector("p").textContent = lines.at(-1);
      this.#parts.ending.show();
    }
  }
}

customElements.define("backrooms-level", BackroomsLevel);
