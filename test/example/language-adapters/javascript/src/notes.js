// Field notes left by earlier wanderers, shown under --help.

const shelf = new Map();
let read = 0;

const emphasized = (strings, ...values) =>
  strings.reduce((text, piece, index) => `${text}${piece}${index < values.length ? values[index].toUpperCase() : ""}`, "");

function note(title, { level = 0 } = {}) {
  return (write) => {
    shelf.set(title, () => {
      read++;
      return `[level ${level}] ${title}: ${write()}`;
    });
    return write;
  };
}

note("almond water")(() => "Drink it. It tastes of almonds, and the hum grows quieter for a while.");
note("smilers", { level: 1 })(() => String.raw`Teeth and eyes in the dark. Walk away\nslowly; it moves on every second step.`);
note("exits", { level: 2 })(() => emphasized`Some say the exit hums at another ${"pitch"}. Some say there is
  no exit, only the walls repeating import, export, and function.`);

// A comment opener inside a pattern, which no reader should take for a comment.
const unwrapped = /\s*\/\*|\*\/\s*|\s+/g;

export function epilog(width = 72) {
  const lines = [];
  for (const [, write] of [...shelf].sort(([left], [right]) => left.localeCompare(right))) {
    let line = "";
    for (const word of write().replace(unwrapped, " ").trim().split(" ")) {
      if (line && line.length + word.length + 1 > width) {
        lines.push(line);
        line = word;
      } else {
        line = line ? `${line} ${word}` : word;
      }
    }
    lines.push(line, "");
  }
  return lines.join("\n").trimEnd();
}

export const notesRead = () => read;
