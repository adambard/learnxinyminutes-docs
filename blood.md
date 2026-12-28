---
name: Blood
filename: learnblood.blood
contributors:
    - ["Swaroop Chitlur", "https://github.com/swaroopch"]
---

Blood is a compiled systems programming language (pre-alpha, `v0.0.25`) with
zero-RC value ownership (no garbage collector and no lifetime annotations),
typed effects (`needs`, `fails`, `provide`), linear types, and explicit
mutation and moves at call sites. It compiles to native binaries and
WebAssembly.

To run this guide locally, run `blood new app`, replace `main.blood` with
`learnblood.blood`, set `entry: "learn_blood.main"` in `package.blood`, and
run `blood check`, `blood test`, or `blood run`.

```blood
// =========================================================================
// 1. Namespaces, Comments, and Visibility
// =========================================================================

// A dotted namespace scopes declarations through the file (or next header).
// Blood has no imports: use qualified paths (`std.num.parse_u64`), or bare
// `@prelude` names like `Vec`, `Option`, `Result`, `Map`, `Set`, `Box`,
// `Ordering`, `NotFound`, `Eq`, `Copy`, `Shared`, `Mutex`, and `Atomic`.
namespace learn_blood

// Only `//` line comments and `///` doc comments exist. Block comments are
// rejected. Write one statement per line; trailing semicolons are optional.
// Paths always use `.`, never `::`.

/// Exported items and struct fields are marked `pub`.
/// Use `priv` to hide helpers and fields from other packages or namespaces.
pub const GREETING: str = "hello"

priv const ANSWER: u64 = 42

// =========================================================================
// 2. Primitives, Numbers, and Strings
// =========================================================================

// Integer types: u8, u16, u32, u64, i8, i16, i32, i64 (no usize).
// Floats: f32, f64 (plus f16). Others: bool, str, and unit `()`.

// Arithmetic (+, -, *, unary -, /, %, shifts) is checked in dev and release
// builds and traps on overflow, divide-by-zero, or out-of-range shifts.
// `@name(...)` is Blood's attribute syntax. `@overflow(wrap)` wraps +, -, *,
// unary - and masks shift counts. Functions implicitly return their final
// expression; omit `-> T` to return unit `()`.
@overflow(wrap)
pub fn wrap_add(a: u8, b: u8) -> u8 {
    a + b
}

pub fn primitives_demo() -> str {
    // `let` bindings are mutable by default (there is no `let mut`).
    // Compound assignments (`+=`, `-=`, `*=`, etc.) work on locals/`mut`.
    let count: u64 = 10
    count += 5

    // Use numeric suffixes like `20u64` when unconstrained; omit them
    // whenever the slot or operand fixes the type.
    // There is no `as` cast; use explicit `.to_*()` conversions.
    let small: u8 = count.to_u8()
    let big: i64 = small.to_i64()

    // Single-quoted char literals are ASCII codes typed by their slot.
    let comma: u8 = ','
    let is_comma = comma == 44

    // `str` is UTF-8 text. `$name` and `${expr}` interpolate `Show` values.
    // Escape a literal dollar sign with `$$`.
    let msg = "$GREETING: n=${big + 1}, comma=$is_comma, cost=$$5"

    // Strings append in place with `.push` (no `+` operator).
    // Raw strings (`r#"..."#`) skip escapes and interpolation.
    let raw = r#"raw\n$ignored"#
    msg.push(" | ")
    msg.push(raw)

    // Triple-quoted strings strip the closing line's indentation.
    let block = """
        line one
        line two
        """
    // `_` discards an unused value (and acts as a wildcard in patterns).
    let _ = block.len() // `.len()` is a method, not a field.
    msg
}

// =========================================================================
// 3. Structs, Enums, Refined Types, and Methods
// =========================================================================

// Ownership is declared once per type:
// - `@derive(Copy)` types copy bitwise.
// - `linear struct` / `linear enum` values require one explicit consumer.
// - Everything else is affine (moved on last use, or copied via `.clone()`).
// `.clone()` is built in; never write `@derive(Clone)`.
// Struct literals support field shorthand (`Vec2 { x, y }`) and struct
// update (`Vec2 { x: 0, ..p }` copies remaining fields from `p`).
@derive(Copy, Eq, Ord, Hash, Show, Default)
pub struct Vec2 {
    x: i64
    y: i64 = 0 // Default field value.
}

// A companion function taking the type as its first parameter is a method.
pub fn Vec2.mag_sq(v: Vec2) -> i64 {
    v.x * v.x + v.y * v.y
}

// Structs cannot contain themselves directly; use `Box<T>` or `Vec<T>`.
pub struct Node {
    val: i64
    next: Option<Box<Node>>
}

// Enums support unit, tuple, single-field named, and multi-field variants.
// Recursive enums are uniquely owned without `Box`.
@derive(Copy, Show, Eq)
pub enum Event {
    Idle
    Move(i64, i64)
    Tick { step: u64 }
    Box { w: i64, h: i64 }
}

pub fn weight(ev: Event) -> i64 {
    // Leading-dot `.Variant` infers the enum type from context in both
    // expressions and patterns; bare `Some(v)`/`None` are refused as
    // expressions. `=>` maps a pattern or binder to its body, and `_`
    // matches any value.
    match ev {
        .Idle => 0,
        .Move(_, _) => 0,
        // A one-field named variant accepts positional arg 0 in calls/arms.
        .Tick(_) => 0,
        .Box { w, h } => w * h,
    }
}

// Refined types enforce a predicate at construction (`Rating(n)` traps;
// `Rating.check(n)` returns `Option<Rating>`).
pub type Rating = u64 where self <= 10

// =========================================================================
// 4. Ownership, Borrows, Views, and Linear Types
// =========================================================================

// On 64-bit targets, `buf<T>` and `str` are 24-byte single-owner values
// (`str` stores up to 23 bytes inline). No hidden refcounts or CoW.

// Parameter modes:
// - `x: T`      read-only borrow (default)
// - `mut x: T`  exclusive mutable borrow (repeat `mut` at call sites)
// - `move x: T` takes ownership (repeat `move` at call sites)
pub fn increment(mut total: u64) {
    total += 1
}

pub fn consume_text(move s: str) -> u64 {
    s.len()
}

// Return `view T` to lend from inputs. `from { a, b }` caps the origins.
pub fn longer(a: str, b: str) -> view str from { a, b } {
    if a.len() >= b.len() { a } else { b }
}

// `provide { Layer } { ... }` supplies a service for the block (Section 9).
// `[u64]` is a slice; pass explicit generic args with `<T>` (no `::`).
// Arena-allocated slices cannot escape their `provide { std.mem.Arena }`.
pub fn arena_sum() -> u64 {
    provide { std.mem.Arena } {
        let buf: [u64] = std.slice.new<u64>(4, 0)
        buf[0] = 10
        buf[1] = 20
        buf[0] + buf[1]
    }
}

// Linear types are sealed to their home namespace and must be consumed.
pub linear struct Ticket {
    id: u64
}

pub fn Ticket.issue(id: u64) -> Ticket {
    Ticket { id } // Field shorthand for `id: id`.
}

pub fn Ticket.redeem(move t: Ticket) -> u64 {
    // Destructure while consuming `t` with `move`.
    let Ticket { id } = move t
    id
}

// Swap ownership without leaving a slot empty using `std.mem.take/replace`.
pub fn take_name(mut slot: str) -> str {
    std.mem.take(mut slot)
}

// =========================================================================
// 5. Collections, Slices, and Bytes
// =========================================================================

// `fails { ... }` declares typed errors this function may raise (Section 8).
pub fn collections_demo() -> u64 fails { NotFound } {
    // `[]` constructs an empty `Vec`, `Map`, or `Set` once its type is known.
    // Non-empty `[1, 2, 3]` builds a typed `Vec` or fixed array `[T; N]`.
    let xs: Vec<u64> = []
    // Dot calls supply `mut` on the receiver automatically.
    xs.push(10)
    xs.push(20)
    xs.push(30)

    // `xs[i]` borrows and traps out of bounds.
    // `get_view` returns `Option<view T>`; `get_cloned` clones.
    // `get` clones and fails `NotFound`.
    // Postfix `?` propagates a failure (or `.None`/`.Err`) to the caller.
    // `is` tests a pattern (Section 6); `??` falls back on any failure or
    // `.None` (Section 8).
    let first = xs[0]
    let second = xs.get_view(1)
    let third = xs.get(2)?
    let has_second = if second is .Some(v) { v == 20 } else { false }

    // `Map` and `Set` are unseeded (use `std.SecureMap` for untrusted keys).
    let counts: Map<str, u64> = Map.new()
    counts.insert("a", 1)
    let a = counts.lookup("a") ?? 0

    let tags: Set<str> = Set.new()
    let _ = tags.insert("ok")

    if has_second { first + third + a + tags.len() } else { 0 }
}

// Fixed-size arrays `[T; N]` (e.g. `b"..."` is `[u8; N]`), `str`, `Vec<T>`,
// and `Bytes` auto-borrow directly to borrowed slice `[u8]` / `[T]` params.
pub fn starts_with_hi(data: [u8]) -> bool {
    data.len() >= 2 && data[0] == 'h' && data[1] == 'i'
}

pub fn bytes_demo() -> str fails { std.Malformed } {
    let b = std.bytes.Bytes.new()
    b.push_str("blood ")
    b.push_u64(2026)
    b.push_byte('!')
    // Open or bounded slicing works on slices, arrays, `Vec`, and `str`.
    let head: [u8] = b.view_of()[..5]
    let _ = head
    // `to_str()` validates UTF-8 and returns an owned `str`.
    b.to_str()?
}

// =========================================================================
// 6. Control Flow and Pattern Matching
// =========================================================================

pub fn describe_opt(opt: Option<i64>) -> i64 {
    // `is` tests a pattern and binds its payload in the true branch.
    // Remember: bare `Some(v)`/`None` are refused as expressions; use `.`.
    if opt is .Some(n) && n > 0 { n } else { 0 }
}

pub fn double_or_zero(opt: Option<i64>) -> i64 {
    // `let ... else` unwraps or exits early.
    let .Some(n) = opt else { return 0 }
    n * 2
}

pub fn match_pair(a: Option<i64>, b: Option<i64>) -> i64 {
    // Tuples `(a, b)` group values (unpack with `let (a, b) = ...` or
    // `.0`/`.1`). `match` is exhaustive with guards and `|` alternatives.
    match (a, b) {
        (.Some(x), .Some(y)) if x > 0 => x + y,
        (.Some(x), .None) | (.None, .Some(x)) => x,
        _ => 0,
    }
}

pub fn loops_demo(n: u64) -> u64 {
    // Ranges: `0..n` (half-open) and `1..=n` (inclusive).
    let acc: u64 = 0
    for i in 1..=n {
        acc += i
    }

    // Iterate `Vec` by borrow (`xs`), in place (`mut xs`), or move.
    let vals: Vec<u64> = [1, 2, 3]
    for v in mut vals {
        v *= 2
    }
    let drained: u64 = 0
    for v in move vals {
        drained += v
    }

    // `for ... else` runs when the loop finishes without `break`.
    let found = for i in 0..5 {
        if i == 9 { break i }
    } else {
        99
    }

    // Stateful `loop` passes updated state via `continue(...)`.
    let fib = loop (k: u64 = 0, a: u64 = 0, b: u64 = 1) {
        if k == 6 { break a }
        continue(k + 1, b, a + b)
    }

    acc + drained + found + fib
}

pub fn pop_sum(mut xs: Vec<u64>) -> u64 {
    let total: u64 = 0
    // `while expr is Pattern` runs until the pattern stops matching.
    // `try xs.pop()` turns a failure into `Result<T, E>` (Section 8);
    // `.ok()` converts a `Result` into `Option<T>`.
    while (try xs.pop()).ok() is .Some(v) {
        total += v
    }
    total
}

// =========================================================================
// 7. Functions, Contracts, Generics, Traits, and Closures
// =========================================================================

// Runtime contracts check entry (`requires`) and exit (`ensures`) clauses.
pub fn clamp_pos(x: i64, max_v: i64) -> i64
    requires max_v >= 0
    ensures { r => r >= 0 && r <= max_v }
{
    if x < 0 { 0 } else if x > max_v { max_v } else { x }
}

// Trailing labeled arguments fill one struct parameter:
// `format_greet("Blood", shout: true)`.
@derive(Copy)
pub struct GreetOpts {
    shout: bool = false
}

pub fn format_greet(name: str, opts: GreetOpts) -> str {
    if opts.shout { "HELLO, $name!" } else { "hello, $name" }
}

// `<T: Trait>` constrains generic parameters. Plain `<T>` on fns/traits/
// impls implicitly requires `Discard`; use `?Discard` for linear values.
pub fn forward<T: ?Discard>(move item: T) -> T {
    item
}

// Traits define shared behavior; `Self` refers to the implementing type.
// `std.Eq` (`==`, `!=`) and `std.Ord` (`<`, `<=`, `>`, `>=`) are the only
// operator traits.
pub trait Label {
    fn label(p: Self) -> str
}

impl Label for Vec2 {
    fn label(v: Vec2) -> str {
        "(${v.x}, ${v.y})"
    }
}

// Brace closures `{ x => ... }` accept `mut`/`move` binders (e.g.
// `{ mut v => ... }`) and `{ => expr }` for zero-arg arguments.
// Arrow types: `A -> B` (unary, right-assoc), `() -> R`, `(A, B) -> R`.
// `from { step }` caps which origins the return value may borrow from
// (here `step`'s captures rather than `val`). Only non-capturing functions
// or closures fit `fn(T) -> R`.
pub fn run_twice<T>(val: T, step: T -> T from { step }) -> T {
    step(step(val))
}

pub fn retry(attempts: u64, f: () -> bool) -> bool {
    loop (i: u64 = 0) {
        if f() { break true }
        if i + 1 >= attempts { break false }
        continue(i + 1)
    }
}

pub fn closures_demo() -> u64 {
    let inc: fn(u64) -> u64 = { x => x + 1 }
    let n = run_twice(10) { x => inc(x) }
    // Trailing closure drops redundant `()` when a binder is present.
    let xs: Vec<u64> = [3, 1, 2]
    xs.sort_by { a, b => a.cmp(b) }
    // Zero-arg trailing closures omit the binder; parenthesize them in `if`.
    if (retry(2) { true }) { n + xs[0] } else { 0 }
}

// =========================================================================
// 8. Failures, try/catch, defer, and errdefer
// =========================================================================

// Return type always precedes `needs { ... }` and `fails { ... }`.
@derive(Copy, Eq, Show)
pub enum ParseErr {
    Empty
    TooBig { value: u64 }
}

pub fn checked_pct(raw: str) -> u64 fails { ParseErr } {
    // `fail` raises an error (`.Empty` infers `ParseErr` from `fails`).
    // `expr catch { ... }` handles one call's failure without `try`.
    if raw.is_empty() { fail .Empty }
    let n = std.num.parse_u64(raw) catch {
        _ => fail .TooBig { value: 0 },
    }
    if n > 100 { fail .TooBig { value: n } }
    n
}

pub fn errors_demo(raw: str) -> u64 {
    // `??` falls back on any failure or `.None`.
    let safe = checked_pct(raw) ?? 50
    // `try { ... } catch { ... }` handles specific failure patterns.
    // Postfix `?` propagates a failure; `{ .. }` ignores remaining fields.
    let handled = try { checked_pct(raw)? } catch {
        ParseErr.Empty => 0,
        ParseErr.TooBig { .. } => 100,
    }
    // `try expr` turns a single-error call into `Result<T, E>`.
    let as_res: Result<u64, ParseErr> = try checked_pct(raw)
    let bonus = if as_res.is_ok() { 1 } else { 0 }
    safe + handled + bonus
}

// `defer` runs LIFO on structured exits (not traps).
// `errdefer` runs only when leaving through a failure.
pub fn defer_demo(should_fail: bool, mut log: Vec<u64>) fails { ParseErr } {
    defer log.push(1)
    errdefer log.push(2)
    if should_fail { fail .Empty }
    log.push(0)
}

// =========================================================================
// 9. Effects: Services, Layers, and Bundles
// =========================================================================

// Services declare external or swappable capabilities. `default` picks the
// layer used automatically by `main` when none is provided.
pub service Formatter default Formatter.Basic {
    fn render(text: str) -> str
}

pub layer Formatter.Basic: Formatter {
    fn render(text: str) -> str { "[$text]" }
}

// Forwarding layers delegate any unlisted public ops via trailing `..`.
pub layer Formatter.Banner: Formatter needs { Formatter } {
    fn render(text: str) -> str {
        let inner = Formatter.render(text)
        "*** $inner ***"
    }
    ..
}

// Bundles combine multiple layers under a single name.
pub bundle TestKit = { std.sys.Clock.Fixed, Formatter.Basic }

pub fn render_msg(text: str) -> str needs { Formatter } {
    Formatter.render(text)
}

// `provide { LayerOrBundle } { ... }` wires services for a block and
// stacks same-service wrapping layers left-to-right above the base
// (see Section 11 for examples).

// =========================================================================
// 10. Concurrency and Synchronization
// =========================================================================

// Structured concurrency requires `needs { std.tasks.Tasks }`.
// Roots provide `std.tasks.PoolTasks` (OS threads; inline on wasm32).
pub fn parallel_demo() -> u64 needs { std.tasks.Tasks } {
    // `scope` joins all forked linear `Task<T, E>` handles before exiting.
    // Numeric suffixes (`20u64`, `0u64`) fix unconstrained literal types.
    let joined = scope {
        let t1 = fork { 20u64 }
        let t2 = fork { 22u64 }
        std.tasks.Task.join_ok(move t1) + std.tasks.Task.join_ok(move t2)
    }

    // `all` runs branches concurrently and cancels siblings on failure.
    let (a, b) = all { 3u64, 4u64 }

    // `par_map` maps over a slice in parallel while preserving order.
    let nums: [u64; 3] = [1, 2, 3]
    let doubled = std.tasks.par_map(nums) { x => x * 2 }

    // `Atomic` and `Mutex` live inline without heap allocations.
    let counter = std.sync.Atomic.new(0u64)
    let _ = counter.fetch_add(1, .Relaxed)
    let lock = std.sync.Mutex.new(10u64)
    lock.with { mut v => v += 5 }
    let locked = std.sync.Mutex.into_inner(move lock)

    // `Shared<T>` is linear atomic-RC; `Channel<T>` is linear MPMC FIFO.
    let shared = std.sync.Shared.new(5u64)
    let seen = shared.with { v => v }
    std.sync.Shared.release(move shared)

    let ch: std.sync.Channel<u64> = std.sync.Channel.new(2)
    let _ = ch.try_send(7)
    let got = match ch.try_recv() {
        .Ok(v) => v,
        _ => 0,
    }
    std.sync.Channel.release(move ch)

    joined + a + b + doubled[2] + counter.load(.Relaxed) + locked + seen + got
}

// =========================================================================
// 11. Testing, Packages, FFI, and Tooling
// =========================================================================

// Tests live inline or in `*_tests.blood`. Failures print value diffs.
// Use `dbg(expr)` while debugging; release builds strip it with a warning.
test "basics and strings" {
    assert ANSWER == 42
    assert wrap_add(250, 10) == 4
    let msg = primitives_demo()
    assert msg.starts_with("hello: n=16, comma=true, cost=$5")
}

test "types, ownership, and linear values" {
    let p = Vec2 { x: 3, y: 4 }
    let q = Vec2 { x: 0, ..p }
    let def_y = Vec2 { x: 3 }
    assert def_y.y == 0
    assert p.mag_sq() == 25
    assert q.label() == "(0, 4)"
    let tail = Node { val: 2, next: .None }
    let node = Node { val: 1, next: .Some(Box.new(tail)) }
    assert node.val == 1
    assert weight(.Idle) == 0 && weight(.Move(1, 2)) == 0
    assert weight(.Tick(99)) == 0
    assert weight(.Box { w: 3, h: 5 }) == 15
    assert Rating(5) == 5
    assert Rating.check(10).is_some()
    assert Rating.check(11).is_none()

    let n: u64 = 1
    increment(mut n)
    assert n == 2
    assert consume_text("abc") == 3
    assert longer("hi", "blood") == "blood"
    assert arena_sum() == 30

    let t = Ticket.issue(7)
    let t2 = forward(move t)
    assert Ticket.redeem(move t2) == 7

    let slot = "keep"
    assert take_name(mut slot) == "keep"
    assert slot.is_empty()
}

test "collections, bytes, control flow, and closures" {
    assert collections_demo()? == 42
    assert starts_with_hi(b"hi!")
    assert bytes_demo()? == "blood 2026!"
    assert describe_opt(.Some(5)) == 5
    assert double_or_zero(.Some(4)) == 8
    assert match_pair(.Some(2), .Some(3)) == 5
    assert loops_demo(4) == 129
    let nums: Vec<u64> = [1, 2, 3]
    assert pop_sum(mut nums) == 6
    assert clamp_pos(20, 10) == 10
    assert format_greet("Blood", shout: true) == "HELLO, Blood!"
    assert closures_demo() == 13
}

test "errors, services, and concurrency" {
    assert errors_demo("42") == 85
    assert errors_demo("") == 50
    assert errors_demo("200") == 150
    let ok_log: Vec<u64> = []
    defer_demo(false, mut ok_log)?
    assert ok_log == [0, 1]
    let err_log: Vec<u64> = []
    assert (try defer_demo(true, mut err_log)).is_err()
    assert err_log == [2, 1]

    // `provide` swaps real host services for deterministic fakes.
    provide { TestKit } {
        assert std.sys.Clock.now() == 0
        assert render_msg("blood") == "[blood]"
    }
    // Wrapping layers compose left to right on top of the base layer.
    provide { Formatter.Basic, Formatter.Banner } {
        assert render_msg("blood") == "*** [blood] ***"
    }
    // `MemFs` keeps filesystem calls in memory.
    provide { std.sys.MemFs } {
        std.sys.write_text("note.txt", "ok")?
        assert std.sys.Fs.read_text("note.txt")? == "ok"
    }
    provide { std.tasks.PoolTasks } {
        assert parallel_demo() == 83
    }
}

// A `(seed: u64)` parameter sweeps seeds 0..7 automatically.
test "seeded clamp" (seed: u64) {
    let v = (seed % 50).to_i64()
    assert clamp_pos(v, 20) <= 20
}

// Manifest (`package.blood`) declares entry point and capability-gated deps:
//   Package {
//       name: "app"
//       entry: "app.main"
//       deps: [Dep { name: "csv", source: .Blood }]
//       caps: [.Stdio, .Fs]
//   }
//
// FFI & WebAssembly:
//   - Declare C imports with `extern service`, exports with `@export("f")`.
//   - `@repr(C)` + `@derive(abi.C)` emit C11 headers (`--emit-header`).
//   - Target Wasm via `blood build mypkg.main --target wasm32-wasip1`.
//
// Everyday CLI commands:
//   blood new app | blood check | blood lint | blood test | blood run
//   blood build app.main -o ./app | blood bench | blood profile app.main
//   blood guide list | blood show --docs SYM | blood map --sig 'std.*'

// =========================================================================
// 12. Entry Point
// =========================================================================

/// `main` returns `()` or a `u8` exit status. `std.os.args()[0]` is the
/// first CLI argument (not the program name).
/// `std.sys.Host` is the root bundle providing OS services (`Stdio`, `Fs`,
/// `Env`, `Clock`, etc.). `e => { ... }` binds the unhandled failure in a
/// multi-statement catch arm.
pub fn main() -> u8 needs { Formatter } {
    provide { std.sys.Host } {
        try {
            let args = std.os.args()
            let who = if args.len() > 0 { args[0] } else { "world" }
            std.sys.Stdio.write_out("${render_msg(who)}\n")?
            0
        } catch {
            e => {
                std.sys.Stdio.eprintln("learn_blood: $e")
                1
            },
        }
    }
}
```

## Further Reading

* [Blood website][site]
* [Blood GitHub repository][repo]
* Offline compiler guide: run `blood guide` or `blood guide list`

[site]: https://blood-lang.org/
[repo]: https://github.com/anomalyco/blood
