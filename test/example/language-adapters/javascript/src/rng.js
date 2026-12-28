// Xorshift32, the generator every noclip shares, so one seed draws the
// same level in every language.

const GOLDEN = 0x9e37_79b9;

export class Xorshift32 {
  #state;

  constructor(seed) {
    this.#state = (seed ^ GOLDEN) >>> 0 || 1;
  }

  #shifted(places) {
    return (this.#state ^ (places > 0 ? this.#state << places : this.#state >>> -places)) >>> 0;
  }

  next() {
    for (const places of [13, -17, 5]) this.#state = this.#shifted(places);
    return this.#state;
  }

  below(bound) {
    if (!(bound > 0)) throw new RangeError("a draw needs at least one choice");
    return this.next() % bound;
  }

  choice(options) {
    return options[this.below(options.length)];
  }

  get [Symbol.toStringTag]() {
    return `Xorshift32(${this.#state.toString(16).padStart(8, "0")})`;
  }
}

export default Xorshift32;
