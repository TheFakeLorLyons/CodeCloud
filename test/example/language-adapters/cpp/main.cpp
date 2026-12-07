// The backrooms command. Prints a level:
//   backrooms noclip --seed 7 --width 8 --height 5 --level 0
// Plays one, with moves from --moves or standard input:
//   backrooms escape --seed 7 --moves ddssa

#include <cstdlib>
#include <iostream>
#include <iterator>
#include <span>
#include <string>
#include <string_view>
#include <vector>

#ifdef BACKROOMS_USE_MODULES
import backrooms;
#else
#include "backrooms/escape.hpp"
#include "backrooms/level.hpp"
#include "backrooms/options.hpp"
#endif

namespace {

void print(const std::vector<std::string>& lines)
{
    for (const auto& line : lines)
        std::cout << line << '\n';
}

backrooms::Level level_for(const backrooms::Options& options)
{
    return backrooms::Level::generate(options.seed, options.width, options.height, options.level);
}

void run_noclip(const backrooms::Options& options)
{
    std::cout << level_for(options);
}

void run_escape(const backrooms::Options& options)
{
    const auto level = level_for(options);
    backrooms::Escape escape{level};
    std::cout << level.banner() << '\n';
    print(escape.draw());
    const std::string moves = options.moves ? *options.moves : std::string{std::istreambuf_iterator<char>{std::cin}, {}};
    for (const auto& line : escape.play(moves))
        std::cout << line << '\n';
    print(escape.draw());
}

}  // namespace

int main(int argc, char** argv)
{
    const std::span<const char* const> arguments{argv, static_cast<std::size_t>(argc)};
    try {
        const std::string_view command = arguments.size() > 1 ? arguments[1] : "";
        if (command != "noclip" && command != "escape")
            throw backrooms::UsageError{"usage: backrooms noclip|escape [--help] [options]"};
        const auto options = backrooms::parse_options(command, arguments.subspan(2));
        if (options.help)
            std::cout << backrooms::usage(command);
        else if (command == "noclip")
            run_noclip(options);
        else
            run_escape(options);
        return EXIT_SUCCESS;
    } catch (const backrooms::UsageError& error) {
        std::cerr << error.what() << '\n';
        return 2;
    }
}
