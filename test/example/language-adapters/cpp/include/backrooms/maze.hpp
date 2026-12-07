// Level 0's corridors: a grid of cells carved into a maze by a walk that
// backs up at dead ends, then opened into rooms.
#pragma once

#include <algorithm>
#include <array>
#include <cstdint>
#include <optional>
#include <ranges>
#include <utility>
#include <vector>

#include "backrooms/random.hpp"

namespace backrooms {

using Cell = int;

enum class Side : std::uint8_t { north = 1, east = 2, south = 4, west = 8 };

struct Step {
    Side side;
    Side opposite;
    int dx;
    int dy;
};

// Every walk, draw, and search goes north, east, south, west, in that order.
inline constexpr std::array<Step, 4> steps{{
    {Side::north, Side::south, 0, -1},
    {Side::east, Side::west, 1, 0},
    {Side::south, Side::north, 0, 1},
    {Side::west, Side::east, -1, 0},
}};

inline constexpr Cell start = 0;

class Maze {
public:
    Maze(int width, int height);

    [[nodiscard]] int width() const noexcept { return width_; }
    [[nodiscard]] int height() const noexcept { return height_; }
    [[nodiscard]] int size() const noexcept { return width_ * height_; }
    [[nodiscard]] auto cells() const noexcept { return std::views::iota(Cell{0}, size()); }
    [[nodiscard]] std::pair<int, int> position(Cell cell) const noexcept { return {cell % width_, cell / width_}; }

    [[nodiscard]] std::optional<Cell> neighbor(Cell cell, const Step& step) const noexcept;
    [[nodiscard]] bool is_open(Cell cell, Side side) const noexcept;
    [[nodiscard]] std::optional<Cell> through(Cell cell, const Step& step) const noexcept;
    [[nodiscard]] std::vector<int> distances(Cell origin) const;
    void open(Cell cell, const Step& step);

private:
    int width_;
    int height_;
    std::vector<std::uint8_t> passages_;
};

template <Random Source>
Maze carve(int width, int height, Source& random)
{
    Maze maze{width, height};
    std::vector<bool> visited(static_cast<std::size_t>(maze.size()));
    std::vector<Cell> trail{start};
    visited[start] = true;
    while (!trail.empty()) {
        const Cell current = trail.back();
        std::vector<Step> unvisited;
        for (const Step& step : steps)
            if (const auto other = maze.neighbor(current, step); other && !visited[*other])
                unvisited.push_back(step);
        if (unvisited.empty()) {
            trail.pop_back();
            continue;
        }
        const Step step = random.choice(unvisited);
        const Cell next = *maze.neighbor(current, step);
        maze.open(current, step);
        visited[next] = true;
        trail.push_back(next);
    }
    for (int rooms = std::max(1, maze.size() / 6); rooms > 0; --rooms) {
        const auto cell = static_cast<Cell>(random.below(static_cast<std::uint32_t>(maze.size())));
        const Step& step = steps[random.below(static_cast<std::uint32_t>(steps.size()))];
        if (maze.neighbor(cell, step))
            maze.open(cell, step);
    }
    return maze;
}

}  // namespace backrooms
