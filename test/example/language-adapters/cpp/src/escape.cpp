#include "backrooms/escape.hpp"

#include <algorithm>
#include <format>
#include <utility>

namespace backrooms {

namespace {

constexpr int water_restores = 4;

template <typename... Visitors>
struct Overloaded : Visitors... {
    using Visitors::operator()...;
};

// The smiler's next cell along the shortest way to its prey.
Cell stalk(const Maze& maze, Cell smiler, Cell prey)
{
    const auto distance = maze.distances(prey);
    if (distance[smiler] == 0)
        return smiler;
    for (const Step& step : steps)
        if (const auto next = maze.through(smiler, step); next && distance[*next] == distance[smiler] - 1)
            return *next;
    return smiler;
}

}  // namespace

std::optional<Move> move_for(char letter) noexcept
{
    switch (letter) {
    case 'w':
        return Walk{steps[0]};
    case 'd':
        return Walk{steps[1]};
    case 's':
        return Walk{steps[2]};
    case 'a':
        return Walk{steps[3]};
    case 'x':
        return Wait{};
    default:
        return std::nullopt;
    }
}

Escape::Escape(const Level& level)
    : level_{level}, sanity_{level.theme().sanity}, smiler_{level.smiler()}, water_{level.water()}
{
}

std::vector<std::string> Escape::draw() const
{
    return level_.draw(player_, smiler_, water_);
}

std::string_view Escape::act(const Move& move)
{
    return std::visit(Overloaded{
                          [this](const Walk& walk) -> std::string_view {
                              const auto next = level_.maze().through(player_, walk.step);
                              if (!next)
                                  return "stays at";
                              player_ = *next;
                              return "to";
                          },
                          [](const Wait&) -> std::string_view { return "waits at"; },
                      },
                      move);
}

std::optional<std::string> Escape::ending() const
{
    if (player_ == level_.exit_cell())
        return std::format("You noclip through the exit into Level {} after {} turns.", level_.theme().number + 1,
                           turn_);
    if (smiler_ == player_)
        return std::format("The smiler grins. Caught on turn {}.", turn_);
    if (sanity_ <= 0)
        return std::format("The hum drowns out your thoughts. Lost on turn {}.", turn_);
    return std::nullopt;
}

Generator<std::string> Escape::play(std::string_view moves)
{
    for (const char letter : moves) {
        const auto move = move_for(letter);
        if (!move)
            continue;
        ++turn_;
        const std::string_view verb = act(*move);
        std::string notes;
        if (water_.erase(player_) > 0) {
            sanity_ = std::min(sanity_ + water_restores, level_.theme().sanity);
            notes += "; drank almond water";
        }
        --sanity_;
        if (smiler_) {
            if (turn_ % 2 == 0)
                smiler_ = stalk(level_.maze(), *smiler_, player_);
            notes += std::format("; smiler {} away", level_.maze().distances(player_)[*smiler_]);
        }
        const auto [x, y] = level_.maze().position(player_);
        co_yield std::format("turn {}: {} {} {},{}; sanity {}{}", turn_, letter, verb, x, y, sanity_, notes);
        if (auto end = ending()) {
            co_yield std::move(*end);
            co_return;
        }
    }
    co_yield std::format("Still wandering after {} turns.", turn_);
}

}  // namespace backrooms
