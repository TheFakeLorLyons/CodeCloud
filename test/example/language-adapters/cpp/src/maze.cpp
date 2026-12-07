#include "backrooms/maze.hpp"

#include <stdexcept>

namespace backrooms {

namespace {

constexpr std::uint8_t bit(Side side) noexcept
{
    return static_cast<std::uint8_t>(side);
}

}  // namespace

Maze::Maze(int width, int height)
    : width_{width}, height_{height}, passages_(static_cast<std::size_t>(width > 0 && height > 0 ? width * height : 0))
{
    if (passages_.empty())
        throw std::invalid_argument{"a maze needs at least one cell"};
}

std::optional<Cell> Maze::neighbor(Cell cell, const Step& step) const noexcept
{
    const auto [x, y] = position(cell);
    const int beyond_x = x + step.dx, beyond_y = y + step.dy;
    if (beyond_x < 0 || beyond_x >= width_ || beyond_y < 0 || beyond_y >= height_)
        return std::nullopt;
    return beyond_y * width_ + beyond_x;
}

bool Maze::is_open(Cell cell, Side side) const noexcept
{
    return (passages_[cell] & bit(side)) != 0;
}

std::optional<Cell> Maze::through(Cell cell, const Step& step) const noexcept
{
    return is_open(cell, step.side) ? neighbor(cell, step) : std::nullopt;
}

void Maze::open(Cell cell, const Step& step)
{
    const Cell other = neighbor(cell, step).value();
    passages_[cell] |= bit(step.side);
    passages_[other] |= bit(step.opposite);
}

std::vector<int> Maze::distances(Cell origin) const
{
    std::vector<int> found(passages_.size(), -1);
    std::vector<Cell> queue{origin};
    found[origin] = 0;
    for (std::size_t head = 0; head < queue.size(); ++head) {
        const Cell cell = queue[head];
        for (const Step& step : steps)
            if (const auto other = through(cell, step); other && found[*other] < 0) {
                found[*other] = found[cell] + 1;
                queue.push_back(*other);
            }
    }
    return found;
}

}  // namespace backrooms
