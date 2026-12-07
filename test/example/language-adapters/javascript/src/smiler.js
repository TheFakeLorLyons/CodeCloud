// The smiler, which closes in one cell at a time along the shortest way.

export const stalk = (maze, smiler, prey) => {
  const distance = maze.distances(prey);
  if (distance[smiler] === 0) return smiler;
  for (const other of maze.exits(smiler)) {
    if (distance[other] === distance[smiler] - 1) return other;
  }
  return smiler;
};
