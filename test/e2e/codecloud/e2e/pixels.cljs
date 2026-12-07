(ns codecloud.e2e.pixels
  "Measures what a region of the screen shows, for checks no hook answers,
  such as whether text stands out from what lies behind it."
  (:require [codecloud.e2e.dom :as dom]
            [promesa.core :as p]))

(defn stats
  "{:luminance :spread :mean} of `clip`, {:x :y :width :height} in CSS
  pixels. The page decodes its own screenshot, which VS Code's workbench
  allows where it refuses a fetch."
  [page clip]
  (p/let [image (.screenshot page (clj->js {:clip clip}))
          measured (dom/evaluate page "async (base64) => {
              const image = new Image();
              image.src = 'data:image/png;base64,' + base64;
              await image.decode();
              const canvas = new OffscreenCanvas(image.naturalWidth, image.naturalHeight);
              const context = canvas.getContext('2d');
              context.drawImage(image, 0, 0);
              const data = context.getImageData(0, 0, image.naturalWidth, image.naturalHeight).data;
              const channel = value => { const c = value / 255; return c <= 0.04045 ? c / 12.92 : Math.pow((c + 0.055) / 1.055, 2.4); };
              let sum = 0, sumSquares = 0, red = 0, green = 0, blue = 0;
              const count = data.length / 4;
              for (let index = 0; index < data.length; index += 4) {
                const luminance = 0.2126 * channel(data[index]) + 0.7152 * channel(data[index + 1]) + 0.0722 * channel(data[index + 2]);
                sum += luminance; sumSquares += luminance * luminance;
                red += data[index]; green += data[index + 1]; blue += data[index + 2];
              }
              const mean = sum / count;
              return {luminance: mean, spread: Math.sqrt(Math.max(0, sumSquares / count - mean * mean)),
                      mean: [red / count, green / count, blue / count]};
            }" (.toString image "base64"))]
    (js->clj measured :keywordize-keys true)))

(defn contrast
  "The WCAG contrast ratio of two relative luminances."
  [first-luminance second-luminance]
  (let [lighter (max first-luminance second-luminance)
        darker (min first-luminance second-luminance)
        ;; WCAG's allowance for flare on a screen.
        flare 0.05]
    (/ (+ lighter flare) (+ darker flare))))
