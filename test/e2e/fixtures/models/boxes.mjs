// A maker of models that builds and exits: node boxes.mjs FOLDER SCRIPT MODEL.
// The script is JSON, a list of boxes with a name, at, size, color, and made_by.
import {readFileSync, writeFileSync} from 'node:fs';

const [, script, model] = process.argv.slice(2);
const corners = [[-1, -1], [1, -1], [1, 1], [-1, 1]];
const sides = [0, 1, 2].flatMap(axis => [-1, 1].map(direction => corners.map(([across, up]) => {
  const point = [0, 0, 0];
  point[axis] = direction / 2;
  point[(axis + 1) % 3] = direction * across / 2;
  point[(axis + 2) % 3] = up / 2;
  return point;
})));
const places = new Float32Array(sides.flat(2));
const order = new Uint16Array(sides.flatMap((_, side) => [0, 1, 2, 0, 2, 3].map(corner => 4 * side + corner)));
const bytes = Buffer.concat([Buffer.from(places.buffer), Buffer.from(order.buffer)]);

try {
  const boxes = JSON.parse(readFileSync(script, 'utf8'));
  writeFileSync(model, JSON.stringify({
    asset: {version: '2.0'},
    scene: 0,
    scenes: [{nodes: boxes.map((_, index) => index)}],
    nodes: boxes.map(({name, at, size, made_by = []}, index) => ({name, mesh: index, translation: at, scale: size, extras: {made_by}})),
    meshes: boxes.map((_, index) => ({primitives: [{attributes: {POSITION: 0}, indices: 1, material: index}]})),
    materials: boxes.map(({color}) => ({pbrMetallicRoughness: {baseColorFactor: [...color, 1], metallicFactor: 0}})),
    accessors: [
      {bufferView: 0, componentType: 5126, count: 24, type: 'VEC3', min: [-0.5, -0.5, -0.5], max: [0.5, 0.5, 0.5]},
      {bufferView: 1, componentType: 5123, count: 36, type: 'SCALAR'}],
    bufferViews: [{buffer: 0, byteOffset: 0, byteLength: places.byteLength}, {buffer: 0, byteOffset: places.byteLength, byteLength: order.byteLength}],
    buffers: [{byteLength: bytes.length, uri: 'data:application/octet-stream;base64,' + bytes.toString('base64')}],
  }));
} catch (error) {
  console.error(error.message);
  process.exit(1);
}
