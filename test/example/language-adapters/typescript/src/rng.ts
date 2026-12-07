// Xorshift32, the generator every noclip shares, so one seed draws the
// same level in every language.

import type { Random } from "./types.ts";

const GOLDEN = 0x9e37_79b9;

export class Xorshift32 implements Random {
  #state: number;

  constructor(seed: number) {
    this.#state = (seed ^ GOLDEN) >>> 0 || 1;
  }

  next(): number {
    let x = this.#state;
    x = (x ^ (x << 13)) >>> 0;
    x = (x ^ (x >>> 17)) >>> 0;
    x = (x ^ (x << 5)) >>> 0;
    return (this.#state = x);
  }

  below(bound: number): number {
    assert(bound > 0, "a draw needs at least one choice");
    return this.next() % bound;
  }

  choice<T>(options: readonly T[]): T {
    return options[this.below(options.length)]!;
  }
}

export function assert(condition: unknown, message: string): asserts condition {
  if (!condition) throw new RangeError(message);
}
