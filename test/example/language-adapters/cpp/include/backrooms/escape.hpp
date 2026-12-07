// Escape: walking a level to its exit before the hum or the smiler catches
// up. Each move is a letter, w a s d to walk and x to wait.
#pragma once

#include <optional>
#include <set>
#include <string>
#include <string_view>
#include <variant>
#include <vector>

#include "backrooms/generator.hpp"
#include "backrooms/level.hpp"

namespace backrooms {

struct Walk {
    Step step;
};

struct Wait {};

using Move = std::variant<Walk, Wait>;

[[nodiscard]] std::optional<Move> move_for(char letter) noexcept;

class Escape {
public:
    explicit Escape(const Level& level);

    // One line for every turn the moves take, then how the escape ended.
    // Letters other than w a s d x are skipped.
    [[nodiscard]] Generator<std::string> play(std::string_view moves);
    [[nodiscard]] std::vector<std::string> draw() const;

private:
    std::string_view act(const Move& move);
    [[nodiscard]] std::optional<std::string> ending() const;

    const Level& level_;
    Cell player_ = start;
    int turn_ = 0;
    int sanity_;
    std::optional<Cell> smiler_;
    std::set<Cell> water_;
};

}  // namespace backrooms
