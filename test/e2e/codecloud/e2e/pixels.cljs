(ns codecloud.e2e.pixels
  "What part of the screen looks like, where no hook can tell."
  (:require [codecloud.e2e.dom :as dom]
            [promesa.core :as p]))

(defn- measured
  "What `measure`, the body of a function of `data`, `width`, and `height`,
  finds in a picture of `clip`. The page decodes its own screenshot, since
  VS Code's workbench refuses a fetch."
  [page clip measure]
  (p/let [image (.screenshot page (clj->js (cond-> {} clip (assoc :clip clip))))
          found (dom/evaluate page (str "async (base64) => {
              const image = new Image();
              image.src = 'data:image/png;base64,' + base64;
              await image.decode();
              const [width, height] = [image.naturalWidth, image.naturalHeight];
              const context = new OffscreenCanvas(width, height).getContext('2d');
              context.drawImage(image, 0, 0);
              const data = context.getImageData(0, 0, width, height).data;
              " measure "}")
                              (.toString image "base64"))]
    (js->clj found :keywordize-keys true)))

(defn blocks
  "The mean [red green blue], from 0 to 255, of each square of the screen,
  `side` pixels wide, by [column row]."
  [page side]
  (p/let [means (measured page nil (str "const [columns, side] = [Math.ceil(width / " side "), " side "];
              const sums = {};
              for (let y = 0; y < height; y++) for (let x = 0; x < width; x++) {
                const key = Math.floor(y / side) * columns + Math.floor(x / side);
                const sum = sums[key] ??= [0, 0, 0, 0];
                const index = 4 * (y * width + x);
                sum[0] += data[index]; sum[1] += data[index + 1]; sum[2] += data[index + 2]; sum[3]++;
              }
              return Object.entries(sums).map(([key, [r, g, b, count]]) =>
                [[key % columns, Math.floor(key / columns)], [r / count, g / count, b / count]]);"))]
    (into {} means)))

(defn stats
  "{:luminance :spread :mean :reddish :greenish}, the last two being the
  shares of pixels tinted so, as behind changed lines by day."
  [page clip]
  (measured page clip "
              const channel = value => { const c = value / 255; return c <= 0.04045 ? c / 12.92 : Math.pow((c + 0.055) / 1.055, 2.4); };
              let sum = 0, sumSquares = 0, red = 0, green = 0, blue = 0, reddish = 0, greenish = 0;
              const tint = 25;
              const count = data.length / 4;
              for (let index = 0; index < data.length; index += 4) {
                const luminance = 0.2126 * channel(data[index]) + 0.7152 * channel(data[index + 1]) + 0.0722 * channel(data[index + 2]);
                sum += luminance; sumSquares += luminance * luminance;
                const [r, g, b] = [data[index], data[index + 1], data[index + 2]];
                red += r; green += g; blue += b;
                if (r - g > tint && r - b > tint) reddish++;
                if (g - r > tint && g - b > tint) greenish++;
              }
              const mean = sum / count;
              return {luminance: mean, spread: Math.sqrt(Math.max(0, sumSquares / count - mean * mean)),
                      mean: [red / count, green / count, blue / count], reddish: reddish / count, greenish: greenish / count};"))

(defn contrast
  "WCAG's ratio."
  [first-luminance second-luminance]
  (let [lighter (max first-luminance second-luminance)
        darker (min first-luminance second-luminance)
        ;; WCAG's allowance for flare on a screen.
        flare 0.05]
    (/ (+ lighter flare) (+ darker flare))))
