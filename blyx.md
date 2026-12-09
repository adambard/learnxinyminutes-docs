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

The example below follows the Blyx 0.5/0.6 portable core specification and runs
directly with `blyxc run learnblyx.blyx`.

```blyx
#!/usr/bin/env blyx
//! Module documentation comments start with `//!`.

// Single-line comments start with two slashes.

/* Block comments can span multiple lines
   /* and can be nested arbitrarily deep. */
   Closing the outer block comment ends it.
*/

// Compile-time top-level constants require an explicit type annotation.
const SCALE: i64 = 2;
const EPSILON: f64 = 1.0e-6;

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
    let explicit: i64 = 1_000;

    // Integer literals also support hexadecimal, octal, and binary bases.
    let hex_val = 0x1F;        // 31
    let oct_val = 0o755;       // 493
    let bin_val = 0b1010_0101; // 165
    assert_eq!(hex_val + oct_val + bin_val, 689);

    // Floating-point numbers are IEEE 754 binary64 (`f64`).
    let pi: f64 = 3.14159;
    let sci: f64 = 1.5e2;
    assert!(sci > pi && EPSILON > 0.0);

    // Booleans, characters, and UTF-8 strings (with standard escapes).
    let active: bool = true && !false;
    let slash: char = '/';
    let greeting: str = "Hello, Blyx!\t\u{21}";
    assert!(active);

    // Use `let mut` for mutable bindings.
    let mut counter: i64 = 0;
    counter += 10;
    counter -= 3;
    assert_eq!(counter, 7);

    // Bitwise and shift operators work on `i64`.
    let masked = (0xFF & 0x0F) | 0x10;
    let shifted = (masked << 1) >> 1;
    assert_eq!(shifted, 31);

    // --------------- //
    // 2. Control Flow //
    // --------------- //

    // `if` / `else` is an expression that returns a value.
    let status = if answer > 40 { "ready" } else { "wait" };
    assert_eq!(status, "ready");

    // `for` iterates over exclusive (`..`) or inclusive (`..=`) ranges.
    let mut sum = 0;
    for i in 1..=5 {
        sum += add(i, i) * SCALE;
    }
    assert_eq!(sum, 60);

    // `while` loops repeat while a boolean condition holds.
    let mut n = 0;
    while n < 4 {
        n += 1;
    }
    assert_eq!(n, 4);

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
    assert_eq!(steps, 4);

    // Pattern matching via `match`.
    assert_eq!(classify(-1), "sentinel");
    assert_eq!(classify(0), "zero");
    assert_eq!(classify(25), "high");
    assert_eq!(classify(10), "normal");

    // --------------- //
    // 3. Vectors      //
    // --------------- //

    // Vector literals hold `f64` elements with value semantics.
    let samples = [1.0, 2.0, 3.0, 4.0];
    let weights = [0.5, 1.0, 1.5, 2.0];
    assert_eq!(len(samples), 4);
    assert_eq!(at(samples, 2), 3.0);

    let energy = weighted_energy(samples, weights);
    assert!(energy > 19.0);

    // --------------- //
    // 4. Output       //
    // --------------- //

    // Built-in macros: `print!`, `println!`, `assert!`, and `assert_eq!`.
    println!(greeting);
    println!(clamp_positive(explicit));
    println!(slash);
    println!(energy);
}
```

## Further Reading

- [Official Website][site]
- [Language Reference][docs]
- [Portable Core Specification (0.5)][spec]
- [GitHub Repository][repo]

[site]: https://www.blyx-lang.space/
[docs]: https://doc.blyx-lang.space/guide/language-reference
[spec]: https://github.com/Rahulchaube1/blyxxxx/blob/blyx-main/docs/spec/0.5.md
[repo]: https://github.com/Rahulchaube1/blyxxxx
