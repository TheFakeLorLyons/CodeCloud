// Runs in every page of the browser jobs, before its own scripts. Drawing in
// software hides what some graphics cards get wrong, so this throws where a
// page sends one of those things, and `harness/errors` tells of it. See
// codecloud.render.driver-faults.
(() => {
  const drawing = WebGL2RenderingContext.prototype;
  const told = new Set();
  const tell = fault => {
    if (told.has(fault)) return;
    told.add(fault);
    setTimeout(() => { throw new Error(fault); });
  };
  const watch = (name, look) => {
    const original = drawing[name];
    drawing[name] = function (...sent) {
      look(this, ...sent);
      return original.apply(this, sent);
    };
  };

  const withoutStencil = new Set(["DEPTH_COMPONENT", "DEPTH_COMPONENT16", "DEPTH_COMPONENT24", "DEPTH_COMPONENT32F"]
    .map(format => drawing[format]));
  for (const name of ["texStorage2D", "texImage2D", "texStorage3D", "texImage3D"]) {
    watch(name, (_context, _target, _level, format) => {
      if (withoutStencil.has(format)) tell("a depth texture without a stencil, which crashes VMware's graphics card");
    });
  }

  const bound = new WeakMap();
  const sizes = new WeakMap();
  watch("bindBuffer", (context, target, buffer) => {
    if (target === drawing.ARRAY_BUFFER) bound.set(context, buffer);
  });
  watch("bufferData", (context, target, data) => {
    const buffer = bound.get(context);
    if (target === drawing.ARRAY_BUFFER && buffer) sizes.set(buffer, typeof data === "number" ? data : data.byteLength);
  });
  const bytesOf = new Map([["BYTE", 1], ["UNSIGNED_BYTE", 1], ["SHORT", 2], ["UNSIGNED_SHORT", 2], ["HALF_FLOAT", 2]]
    .map(([type, bytes]) => [drawing[type], bytes]));
  watch("vertexAttribPointer", (context, _index, components, type, _normalized, bytesBetween) => {
    const shared = bytesBetween > components * (bytesOf.get(type) ?? 4);
    if (shared && sizes.get(bound.get(context)) < 2 * bytesBetween) {
      tell("a buffer that attributes share with room for one instance, which VMware's graphics card misreads");
    }
  });
})();
