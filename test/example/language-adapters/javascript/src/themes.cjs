// The levels' looks, in CommonJS, as older Backrooms tools still keep them.
"use strict";

module.exports = {
  glyphs: Object.freeze({ player: "@", smiler: "S", exit: "E", water: "~" }),

  numbered(number) {
    const found = module.exports.themes.find((theme) => theme.number === number);
    if (!found) throw new RangeError(`no level ${number} in these Backrooms`);
    return found;
  },
};

module.exports.themes = Object.freeze([
  { number: 0, title: "The Lobby", wall: "#", floor: ".", sanity: 10 },
  { number: 1, title: "Habitable Zone", wall: "%", floor: ",", sanity: 8 },
  { number: 2, title: "Pipe Dreams", wall: "=", floor: ":", sanity: 6 },
]);
