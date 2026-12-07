module;

#include "backrooms/escape.hpp"
#include "backrooms/generator.hpp"
#include "backrooms/level.hpp"
#include "backrooms/notes.hpp"
#include "backrooms/options.hpp"

export module backrooms:play;

import :maze;

export namespace backrooms {
using backrooms::Escape;
using backrooms::Generator;
using backrooms::Glyph;
using backrooms::Level;
using backrooms::Move;
using backrooms::move_for;
using backrooms::Options;
using backrooms::parse_options;
using backrooms::Theme;
using backrooms::themes;
using backrooms::usage;
using backrooms::UsageError;
using backrooms::Wait;
using backrooms::Walk;
}  // namespace backrooms

export namespace backrooms::lore {
using backrooms::lore::epilog;
}  // namespace backrooms::lore
