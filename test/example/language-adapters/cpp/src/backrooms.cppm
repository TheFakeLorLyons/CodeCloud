// The library as a C++20 module, built when BACKROOMS_USE_MODULES is on, so
// main.cpp can say import backrooms; in place of its includes. Each
// partition exports names the headers in its global module fragment declare.
export module backrooms;

export import :maze;
export import :play;
