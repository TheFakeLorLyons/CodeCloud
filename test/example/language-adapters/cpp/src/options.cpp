#include "backrooms/options.hpp"

#include <algorithm>
#include <array>
#include <charconv>
#include <format>
#include <limits>
#include <type_traits>

#include "backrooms/notes.hpp"

namespace backrooms {

namespace {

template <auto field>
void assign(Options& options, std::uint64_t number)
{
    using Field = std::remove_reference_t<decltype(options.*field)>;
    options.*field = static_cast<Field>(number);
}

struct NumericOption {
    std::string_view flag;
    std::uint64_t low;
    std::uint64_t high;
    void (*set)(Options&, std::uint64_t);
};

// The whole numbers each numeric option takes, low and high inclusive.
constexpr std::array numeric_options{
    NumericOption{"--seed", 0, std::numeric_limits<std::uint32_t>::max(), &assign<&Options::seed>},
    NumericOption{"--width", 1, 1000, &assign<&Options::width>},
    NumericOption{"--height", 1, 1000, &assign<&Options::height>},
    NumericOption{"--level", 0, 2, &assign<&Options::level>},
};

std::uint64_t whole_number(const NumericOption& option, std::string_view text)
{
    std::uint64_t number = 0;
    const char* const last = text.data() + text.size();
    const auto [end, error] = std::from_chars(text.data(), last, number);
    if (text.empty() || error != std::errc{} || end != last || number < option.low || number > option.high)
        throw UsageError{std::format("{} takes a whole number from {} to {}", option.flag, option.low, option.high)};
    return number;
}

}  // namespace

Options parse_options(std::string_view command, std::span<const char* const> arguments)
{
    Options options;
    for (std::size_t index = 0; index < arguments.size(); index += 2) {
        const std::string_view flag = arguments[index];
        const std::optional<std::string_view> value =
            index + 1 < arguments.size() ? std::optional<std::string_view>{arguments[index + 1]} : std::nullopt;
        if (flag == "-h" || flag == "--help") {
            options.help = true;
            return options;
        }
        if (const auto found = std::ranges::find(numeric_options, flag, &NumericOption::flag);
            found != numeric_options.end())
            found->set(options, whole_number(*found, value.value_or("")));
        else if (flag == "--moves" && command == "escape") {
            if (!value)
                throw UsageError{"--moves takes a value"};
            options.moves = std::string{*value};
        } else {
            throw UsageError{std::format("unknown option {}", flag)};
        }
    }
    return options;
}

std::string usage(std::string_view command)
{
    return std::format("usage: backrooms {} [--seed N] [--width W] [--height H] [--level 0|1|2]{}\n\n{}", command,
                       command == "escape" ? " [--moves wasdx]" : "", lore::epilog());
}

}  // namespace backrooms
