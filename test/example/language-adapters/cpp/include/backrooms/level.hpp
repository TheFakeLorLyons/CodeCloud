// A level of the Backrooms: its theme, its exit, the almond water lying
// about, and where the smiler waits, drawn as text.
#pragma once

#include <algorithm>
#include <array>
#include <cstdint>
#include <optional>
#include <ostream>
#include <set>
#include <string>
#include <string_view>
#include <vector>

#include "backrooms/maze.hpp"

namespace backrooms {

struct Theme {
    int number;
    std::string_view title;
    char wall;
    char floor;
    int sanity;
};

inline constexpr std::array themes{
    Theme{0, "The Lobby", '#', '.', 10},
    Theme{1, "Habitable Zone", '%', ',', 8},
    Theme{2, "Pipe Dreams", '=', ':', 6},
};

static_assert(std::ranges::all_of(themes, [](const Theme& theme) { return theme.sanity > 0; }),
              "every level leaves some sanity to lose");

enum class Glyph : char { player = '@', smiler = 'S', exit = 'E', water = '~' };

class Level {
public:
    [[nodiscard]] static Level generate(std::uint32_t seed, int width, int height, int number = 0);

    [[nodiscard]] const Theme& theme() const noexcept { return *theme_; }
    [[nodiscard]] const Maze& maze() const noexcept { return maze_; }
    [[nodiscard]] Cell exit_cell() const noexcept { return exit_; }
    [[nodiscard]] const std::set<Cell>& water() const noexcept { return water_; }
    [[nodiscard]] std::optional<Cell> smiler() const noexcept { return smiler_; }

    [[nodiscard]] std::string banner() const;
    [[nodiscard]] std::string summary() const;
    [[nodiscard]] std::vector<std::string> draw(Cell player, std::optional<Cell> smiler,
                                                const std::set<Cell>& water) const;

    friend std::ostream& operator<<(std::ostream& out, const Level& level);

private:
    Level(const Theme& theme, std::uint32_t seed, Maze maze);

    const Theme* theme_;
    std::uint32_t seed_;
    Maze maze_;
    Cell exit_ = start;
    std::set<Cell> water_;
    std::optional<Cell> smiler_;
};

}  // namespace backrooms
