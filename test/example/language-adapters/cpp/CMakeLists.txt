# Builds build/backrooms:
#   cmake -B build && cmake --build build
# With the library as a C++20 module instead of headers (CMake 3.28 or later,
# the Ninja generator, and Clang 16, GCC 14, or MSVC 17.4 or later):
#   cmake -B build -G Ninja -DBACKROOMS_USE_MODULES=ON && cmake --build build
cmake_minimum_required(VERSION 3.20)
project(backrooms LANGUAGES CXX)

option(BACKROOMS_USE_MODULES "Build the backrooms module and import it in main.cpp" OFF)

set(CMAKE_CXX_STANDARD 20)
set(CMAKE_CXX_STANDARD_REQUIRED ON)
set(CMAKE_CXX_EXTENSIONS OFF)

add_library(backrooms_library STATIC
  src/escape.cpp
  src/level.cpp
  src/maze.cpp
  src/notes.cpp
  src/options.cpp)
target_include_directories(backrooms_library PUBLIC include)
target_compile_options(backrooms_library PRIVATE
  "$<IF:$<CXX_COMPILER_ID:MSVC>,/W4,-Wall;-Wextra;-Wpedantic>")

add_executable(backrooms main.cpp)
target_link_libraries(backrooms PRIVATE backrooms_library)

if(BACKROOMS_USE_MODULES)
  if(CMAKE_VERSION VERSION_LESS 3.28)
    message(FATAL_ERROR "BACKROOMS_USE_MODULES needs CMake 3.28 or later")
  endif()
  target_sources(backrooms_library PUBLIC
    FILE_SET modules TYPE CXX_MODULES FILES
      src/backrooms.cppm
      src/backrooms-maze.cppm
      src/backrooms-play.cppm)
  target_compile_definitions(backrooms PRIVATE BACKROOMS_USE_MODULES)
  set_target_properties(backrooms PROPERTIES CXX_SCAN_FOR_MODULES ON)
endif()
