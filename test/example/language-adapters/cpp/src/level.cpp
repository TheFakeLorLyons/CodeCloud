#include "backrooms/level.hpp"

#include <algorithm>
#include <format>
#include <iterator>
#include <stdexcept>
#include <utility>

namespace backrooms {

namespace {

const Theme& theme_numbered(int number)
{
    const auto found = std::ranges::find(themes, number, &Theme::number);
    if (found == themes.end())
        throw std::out_of_range{std::format("no level {} in these Backrooms", number)};
    return *found;
}

constexpr char symbol(Glyph glyph) noexcept
{
    return static_cast<char>(glyph);
}

}  // namespace

Level::Level(const Theme& theme, std::uint32_t seed, Maze maze) : theme_{&theme}, seed_{seed}, maze_{std::move(maze)}
{
}

Level Level::generate(std::uint32_t seed, int width, int height, int number)
{
    Xorshift32 random{seed};
    Level level{theme_numbered(number), seed, carve(width, height, random)};
    const auto from_start = level.maze_.distances(start);
    level.exit_ = static_cast<Cell>(std::ranges::max_element(from_start) - from_start.begin());
    const int cells = level.maze_.size();
    const auto wanted = static_cast<std::size_t>(std::max(1, cells / 10));
    while (level.water_.size() < wanted) {
        const auto cell = static_cast<Cell>(random.below(static_cast<std::uint32_t>(cells)));
        if (cell != start && cell != level.exit_)
            level.water_.insert(cell);
    }
    const int threshold = (from_start[level.exit_] + 1) / 2;
    std::vector<Cell> candidates;
    std::ranges::copy_if(level.maze_.cells(), std::back_inserter(candidates), [&](Cell cell) {
        return from_start[cell] >= threshold && cell != level.exit_ && !level.water_.contains(cell);
    });
    if (!candidates.empty())
        level.smiler_ = random.choice(candidates);
    return level;
}

std::string Level::banner() const
{
    return std::format("Level {}: {}, seed {}, {} by {}", theme_->number, theme_->title, seed_, maze_.width(),
                       maze_.height());
}

std::string Level::summary() const
{
    return std::format("The exit is {} steps away. Almond water: {}. The smiler is {}.", maze_.distances(start)[exit_],
                       water_.size(), smiler_ ? "lurking" : "absent");
}

std::vector<std::string> Level::draw(Cell player, std::optional<Cell> smiler, const std::set<Cell>& water) const
{
    const auto glyph = [&](Cell cell) {
        if (cell == player)
            return symbol(Glyph::player);
        if (cell == smiler)
            return symbol(Glyph::smiler);
        if (cell == exit_)
            return symbol(Glyph::exit);
        return water.contains(cell) ? symbol(Glyph::water) : theme_->floor;
    };
    std::vector<std::string> rows(2 * maze_.height() + 1, std::string(2 * maze_.width() + 1, theme_->wall));
    for (const Cell cell : maze_.cells()) {
        const auto [x, y] = maze_.position(cell);
        auto& row = rows[2 * y + 1];
        row[2 * x + 1] = glyph(cell);
        if (maze_.is_open(cell, Side::east))
            row[2 * x + 2] = theme_->floor;
        if (maze_.is_open(cell, Side::south))
            rows[2 * y + 2][2 * x + 1] = theme_->floor;
    }
    return rows;
}

std::ostream& operator<<(std::ostream& out, const Level& level)
{
    out << level.banner() << '\n';
    for (const auto& row : level.draw(start, level.smiler_, level.water_))
        out << row << '\n';
    return out << level.summary() << '\n';
}

}  // namespace backrooms
