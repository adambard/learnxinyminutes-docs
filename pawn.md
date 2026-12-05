---
name: Pawn
filename: learnpawn.sma
contributors:
  - - "Sergey Shorokhov (submitter; AI-assisted)"
    - "https://github.com/wopox1337"
---

Pawn is a C-like language embedded in other programs. A compiler turns
source into bytecode for the Pawn virtual machine. The host provides most
of the functions that do I/O or interact with the outside world.

This tour uses **AMX Mod X 1.10**, a Pawn host for GoldSrc game servers.
The code below is a complete plugin: save it as `learnpawn.sma` and run
`amxxpc learnpawn.sma -iinclude` from the AMX Mod X scripting directory.
Compilation creates a `.amxx` file. The examples print to the server
console when the plugin is loaded in AMX Mod X.

```pawn
// The AMX Mod X include declares host functions such as server_print.
#include <amxmodx>

// Pawn can infer statement endings at line breaks. Require semicolons
// here so the examples use the same style across lines.
#pragma semicolon 1

#define LABEL_CAPACITY 24
const STARTING_SCORE = 7;

enum RoundState
{
    Round_Waiting,
    Round_Running,
    Round_Complete
};

// An enum can also name offsets in an array. The _: makes these offsets
// untagged; Item is the total row width, not a C-style struct type.
enum _:Item
{
    ItemName[LABEL_CAPACITY],
    ItemCount
};

new g_Items[][Item] =
{
    { "apple", 2 },
    { "pear", 3 }
};

new g_Rounds;

// Pawn's basic storage unit is a cell (32 bits in AMX Mod X).
// Float: and bool: are tags checked by the compiler, not storage sizes.
Float:score_fraction(score, maximum)
{
    if (maximum == 0)
    {
        return 0.0;
    }

    // float() converts an integer. Retagging its bits is not conversion.
    return float(score) / float(maximum);
}

// Scalar arguments normally pass by value. & passes a reference instead.
add_points(&score, points = 1)
{
    score += points;
}

// Arrays are passed by reference; const makes the input read-only.
// Pass the length explicitly for a parameter with no declared size.
sum_counts(const counts[], length)
{
    new total;
    for (new i = 0; i < length; i++)
    {
        total += counts[i];
    }
    return total;
}

describe_score(score, output[], max_chars)
{
    // Pawn switch cases do not fall through. No break is required.
    switch (score)
    {
        case 0: copy(output, max_chars, "empty");
        case 1 .. 4: copy(output, max_chars, "low");
        default: copy(output, max_chars, "ready");
    }
}

// AMX Mod X calls this public function on plugin initialization.
// A standalone Pawn host may instead look for main() or another entry.
public plugin_init()
{
    register_plugin("Pawn Tour", "1.0", "Pawn example");
    g_Rounds++;

    new score = STARTING_SCORE;
    add_points(score);
    add_points(score, 2);               // score is now 10

    new Float:fraction = score_fraction(score, 20);
    new bool:is_ready = score >= 10;
    new RoundState:round_state = Round_Running;

    if (is_ready && round_state == Round_Running)
    {
        server_print("Round %d, score fraction %.2f", g_Rounds, fraction);
    }

    new counts[4] = { 2, 4, ... };        // 2, 4, 6, 8 (repeat the step)
    server_print("Sum: %d", sum_counts(counts, sizeof counts));

    // Strings are null-terminated arrays. Here the buffer holds at most
    // 23 characters plus the terminator. charsmax is an AMXX helper.
    new status_text[LABEL_CAPACITY];
    describe_score(score, status_text, charsmax(status_text));
    server_print("Status: %s", status_text);

    for (new i = 0; i < sizeof g_Items; i++)
    {
        server_print("%s: %d", g_Items[i][ItemName], g_Items[i][ItemCount]);
    }

    // AMXX Pawn uses ^ escapes by default: ^" is a literal double quote.
    server_print("One ^"quoted^" word");
}
```

A `public` function is exported so the host can call it. A `native`
declaration describes a function the host implements; declaring one
does not provide an implementation. A `forward` declares a function
signature in advance. A `stock` function is compiled only when needed,
which makes it useful in include files.

For more, see the [Pawn Language Guide][pawn-guide] and the
[AMX Mod X API reference][amxx-api].

[pawn-guide]: https://www.compuphase.com/pawn/pawn.htm
[amxx-api]: https://www.amxmodx.org/api/
