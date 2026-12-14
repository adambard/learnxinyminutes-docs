---
name: Blyx
filename: learnblyx.blyx
contributors:
    - ["Rahul Chaube", "https://github.com/Rahulchaube1"]
---

Blyx is a compiled programming language designed for predictable numerical
workloads, systems code, and portable execution. It ships a hosted bytecode VM,
a WebAssembly browser runtime, a self-hosted native x86-64 compiler, and a
C/Python embedding interface.

Save the example as `learnblyx.blyx` and run `blyxc run learnblyx.blyx` with
Blyx 0.6.0. The comments beside the print statements show the expected output.

```blyx
//! Module documentation comments start with `//!`.

// Single-line comments start with two slashes.

/* Block comments can span multiple lines
   /* and can be nested arbitrarily deep. */
   Closing the outer block comment ends it.
*/

/// Item documentation comments start with `///`.
/// Functions declare typed parameters and an optional return type (`->`).
/// A block's trailing expression (without a semicolon) is its return value.
fn add(a: i64, b: i64) -> i64 {
    a + b
}

// Early returns use the `return` keyword.
fn clamp_positive(value: i64) -> i64 {
    if value <= 0 {
        return 0;
    }
    value
}

// Pattern matching with literals, negative integers, guards, and wildcards.
fn classify(score: i64) -> str {
    match score {
        -1 => "sentinel",
        0 => "zero",
        n if n > 20 => "high",
        _ => "normal",
    }
}

// Vectors hold ordered IEEE 754 f64 coordinates with deterministic
// parallel reductions (`parallel_sum` and `parallel_dot`).
fn weighted_energy(values: vector, weights: vector) -> f64 {
    let dot = parallel_dot(values, weights);
    let total = parallel_sum(values);
    dot + total * 0.5
}

// Every executable Blyx program defines a parameterless `main` function.
fn main() {
    // --------------- //
    // 1. Bindings     //
    // --------------- //

    // Variables are immutable by default; type annotations are optional.
    let answer = 42;
    let scale: i64 = 2;
    let epsilon: f64 = 1.0e-6;
    let explicit: i64 = 1_000;

    // Integer literals also support hexadecimal, octal, and binary bases.
    let hex_val = 0x1F;        // 31
    let oct_val = 0o755;       // 493
    let bin_val = 0b1010_0101; // 165
    println!(hex_val + oct_val + bin_val); // 689

    // Floating-point numbers are IEEE 754 binary64 (`f64`).
    let pi: f64 = 3.14159;
    let sci: f64 = 1.5e2;
    println!(sci > pi && epsilon > 0.0); // true

    // Booleans, characters, and UTF-8 strings (with standard escapes).
    let active: bool = true && !false;
    let slash: char = '/';
    let greeting: str = "Hello, Blyx!\t\u{21}";
    println!(active); // true

    // Use `let mut` for mutable bindings.
    let mut counter: i64 = 0;
    counter += 10;
    counter -= 3;
    println!(counter); // 7

    // Bitwise and shift operators work on `i64`.
    let masked = (0xFF & 0x0F) | 0x10;
    let shifted = (masked << 1) >> 1;
    println!(shifted); // 31

    // --------------- //
    // 2. Control Flow //
    // --------------- //

    // `if` / `else` is an expression that returns a value.
    let status = if answer > 40 { "ready" } else { "wait" };
    println!(status); // ready

    // `for` iterates over exclusive (`..`) or inclusive (`..=`) ranges.
    let mut sum = 0;
    for i in 1..=5 {
        sum += add(i, i) * scale;
    }
    println!(sum); // 60

    // `while` loops repeat while a boolean condition holds.
    let mut n = 0;
    while n < 4 {
        n += 1;
    }
    println!(n); // 4

    // `loop` creates an unbounded loop controlled by `continue` and `break`.
    let mut steps = 0;
    loop {
        steps += 1;
        if steps == 2 {
            continue;
        }
        if steps >= 4 {
            break;
        }
    }
    println!(steps); // 4

    // Pattern matching via `match`.
    println!(classify(-1)); // sentinel
    println!(classify(0)); // zero
    println!(classify(25)); // high
    println!(classify(10)); // normal

    // --------------- //
    // 3. Vectors      //
    // --------------- //

    // Vector literals hold `f64` elements with value semantics.
    let samples = [1.0, 2.0, 3.0, 4.0];
    let weights = [0.5, 1.0, 1.5, 2.0];
    println!(len(samples)); // 4
    println!(at(samples, 2)); // 3

    let energy = weighted_energy(samples, weights);
    // The dot product is 15. Half the sample sum adds 5.
    println!(energy); // 20

    // --------------- //
    // 4. Output       //
    // --------------- //

    // Use `println!` to print one value per line.
    println!(greeting);
    println!(clamp_positive(explicit)); // 1000
    println!(slash); // /
    println!(answer); // 42
}
```

## Further Reading

- [Official Website][site]
- [Language Reference][docs]
- [Portable Core Specification (0.5)][spec]
- [Blyx 0.6 execution profiles][profiles]
- [GitHub Repository][repo]

[site]: https://www.blyx-lang.space/
[docs]: https://doc.blyx-lang.space/guide/language-reference
[spec]: https://github.com/Rahulchaube1/blyxxxx/blob/blyx-main/docs/spec/0.5.md
[profiles]: https://github.com/Rahulchaube1/blyxxxx/blob/blyx-main/docs/spec/0.6.md
[repo]: https://github.com/Rahulchaube1/blyxxxx
