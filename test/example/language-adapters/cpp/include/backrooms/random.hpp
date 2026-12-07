// Xorshift32, the generator every noclip shares, so one seed draws the same
// level in every language.
#pragma once

#include <concepts>
#include <cstdint>
#include <iterator>
#include <ranges>
#include <stdexcept>

namespace backrooms {

template <typename Source>
concept Random = requires(Source source, std::uint32_t bound) {
    { source.next() } -> std::same_as<std::uint32_t>;
    { source.below(bound) } -> std::same_as<std::uint32_t>;
};

class Xorshift32 {
public:
    constexpr explicit Xorshift32(std::uint32_t seed) noexcept : state_{(seed ^ golden) != 0 ? seed ^ golden : 1} {}

    constexpr std::uint32_t next() noexcept
    {
        state_ ^= state_ << 13;
        state_ ^= state_ >> 17;
        state_ ^= state_ << 5;
        return state_;
    }

    constexpr std::uint32_t below(std::uint32_t bound)
    {
        if (bound == 0)
            throw std::invalid_argument{"a draw needs at least one choice"};
        return next() % bound;
    }

    template <std::ranges::random_access_range Options>
    constexpr std::ranges::range_value_t<Options> choice(const Options& options)
    {
        return std::ranges::begin(options)[below(static_cast<std::uint32_t>(std::ranges::size(options)))];
    }

private:
    static constexpr std::uint32_t golden = 0x9E37'79B9;
    std::uint32_t state_;
};

static_assert(Random<Xorshift32>);
static_assert(Xorshift32{7}.next() == 0x5110'A6FE, "seed 7 draws the same first number in every language");

}  // namespace backrooms
