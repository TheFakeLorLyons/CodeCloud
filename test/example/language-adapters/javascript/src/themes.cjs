// The levels' looks, in CommonJS, as older Backrooms tools still keep them.
"use strict";

const themes = [
  { number: 0, title: "The Lobby", wall: "#", floor: ".", sanity: 10 },
  { number: 1, title: "Habitable Zone", wall: "%", floor: ",", sanity: 8 },
  { number: 2, title: "Pipe Dreams", wall: "=", floor: ":", sanity: 6 },
];

function numbered(number) {
  const found = themes.find((theme) => theme.number === number);
  if (!found) throw new RangeError(`no level ${number} in these Backrooms`);
  return found;
}

exports.themes = themes;
exports.numbered = numbered;
module.exports.glyphs = Object.freeze({ player: "@", smiler: "S", exit: "E", water: "~" });
