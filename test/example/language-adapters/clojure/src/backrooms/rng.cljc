(ns backrooms.rng
  "Xorshift32, the generator every noclip shares, so one seed draws the same
  level in every language.")

(def ^:private golden 0x9E3779B9)

(defn- unsigned32
  "`x` as an unsigned 32-bit number, which the JVM keeps in a long and
  JavaScript gets back from >>>."
  [x]
  #?(:clj (bit-and x 0xFFFFFFFF)
     :cljs (unsigned-bit-shift-right x 0)))

(defn- step [x]
  (as-> x x
    (unsigned32 (bit-xor x (bit-shift-left x 13)))
    (unsigned32 (bit-xor x (unsigned-bit-shift-right x 17)))
    (unsigned32 (bit-xor x (bit-shift-left x 5)))))

(defprotocol Random
  (next! [random] "The next number, from zero below 2^32.")
  (below! [random bound])
  (choice! [random options]))

(deftype Xorshift32 [state]
  Random
  (next! [_] (vswap! state step))
  (below! [this bound]
    {:pre [(pos? bound)]}
    (mod (next! this) bound))
  (choice! [this options]
    (nth options (below! this (count options)))))

(defn xorshift32 [seed]
  (let [state (unsigned32 (bit-xor seed golden))]
    (->Xorshift32 (volatile! (if (zero? state) 1 state)))))
