# Noclip in C++

C++20, with `std::format`, which GCC's standard library has from 13 and LLVM's from 17. One program, `backrooms`, takes `noclip` or `escape` first.

```sh
cmake -B build && cmake --build build
build/backrooms noclip --seed 7
build/backrooms escape --seed 7 --moves ssdddwdsssdwddwwwaaaaas
c++ -std=c++20 -Iinclude main.cpp src/*.cpp -o backrooms   # without CMake
```

With MinGW on Windows, `-static` gives the program its own C++ runtime. Without it, the program loads `libstdc++-6.dll` from the first folder on the PATH that holds one, and an older copy there stops it from starting.

With CMake 3.28 or later, the Ninja generator, and Clang 16, GCC 14, or MSVC 17.4 or later, `-DBACKROOMS_USE_MODULES=ON` builds the library as a module as well, and `main.cpp` imports it in place of its includes.

| File | Shows |
| --- | --- |
| `main.cpp` | Subcommands, a `span` over the arguments, and `import backrooms;` behind a macro |
| `include/backrooms/random.hpp` | A concept, a `constexpr` class with a constrained member template, and a `static_assert` that draws a number while compiling |
| `include/backrooms/maze.hpp`, `src/maze.cpp` | A scoped enum, `std::optional`, ranges, `if` with an initializer, structured bindings, and a function template |
| `include/backrooms/level.hpp`, `src/level.cpp` | A private constructor behind a static factory, a friend `operator<<`, lambdas, and `std::format` |
| `include/backrooms/generator.hpp` | A coroutine generator with its promise type and a sentinel |
| `include/backrooms/escape.hpp`, `src/escape.cpp` | `std::variant` visited through an overload set, and `co_yield` |
| `include/backrooms/options.hpp`, `src/options.cpp` | A pointer to member as a template argument, `std::from_chars`, and an exception class of its own |
| `src/notes.cpp` | A raw string holding lines that look like an import, an include, and comments |
| `src/backrooms.cppm`, `backrooms-maze.cppm`, `backrooms-play.cppm` | A module with two partitions exporting what the headers in their global module fragments declare |
