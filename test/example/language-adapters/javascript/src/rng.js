// Xorshift32, the generator every noclip shares, so one seed draws the
// same level in every language.

const GOLDEN = 0x9e37_79b9;

export class Xorshift32 {
  #state;

  constructor(seed) {
    this.#state = (seed ^ GOLDEN) >>> 0 || 1;
  }

  next() {
    let x = this.#state;
    x = (x ^ (x << 13)) >>> 0;
    x = (x ^ (x >>> 17)) >>> 0;
    x = (x ^ (x << 5)) >>> 0;
    return (this.#state = x);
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
