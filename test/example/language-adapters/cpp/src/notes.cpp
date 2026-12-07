#include "backrooms/notes.hpp"

namespace backrooms::lore {

// The raw string holds lines a careless reader could take for code: an
// import, an include, and comment markers. All of it is text.
std::string_view epilog() noexcept
{
    return R"notes([level 0] almond water: Drink it. It tastes of almonds, and the hum
grows quieter for a while.

[level 2] exits: Some say the exit hums at another pitch, a thing of
import to anyone listening for it. Others found only a note pinned up:
#include "exit.h" // not found
/* and the rest of the page was torn away */

[level 1] smilers: Teeth and eyes in the dark. Walk away slowly; it
moves on every second step.
)notes";
}

}  // namespace backrooms::lore
