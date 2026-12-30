---
name: Fid
filename: learnfid.fd
contributors:
    - ["mehdi-berel", "https://github.com/mehdi-berel"]
---

[Fid](https://fid-lang.org) is a systems programming language with borrow
checking (lifetimes usually inferred), capability grants on imports and
effect tracking. Its compiler, Fides, is written in Fid and builds itself
to a byte-identical fixpoint — no LLVM, no assembler, no linker, no GC.

One `fid` binary is the compiler, interpreter, test runner, formatter,
linter, debugger, fuzzer and language server.

```sh
fid run hello.fd                 # interpret it: no build step
fid emit hello.fd -o hello.exe   # native executable, no toolchain needed
fid ccompile hello.fd -o hello   # or compile through C, for more targets
```

Fid is pre-1.0: read the [reference](https://fid-lang.org/docs) for what
is stable. This page covers Fid as of v0.8.

## Comments and printing

```
// Line comments are the only comments; there are no block comments.

fn main() -> i64 {
    println("Hello, world!");   // println takes a string or a number
    println(42);
    return 0;                   // main returns the process exit code
}
```

## Variables, values and numbers

```
fn main() -> i64 {
    val language = "Fid";   // val: cannot be rebound; type is inferred
    var count: i64 = 0;     // var: can be assigned; annotation optional
    count = count + 1;

    // Neither val nor var makes the *value* deeply immutable: a val Vec
    // can still be pushed to. val only forbids rebinding the name.

    // i64 is the default integer type.
    // Also: i8 i32 u8 u16 u32 u64 i128 u128 f32 f64 bool str.
    val big: i64 = 1_000_000;      // underscores in literals
    val hex: i64 = 0xff;           // 255; also 0b1010, 0o17
    val pi: f64 = 3.14159;

    // Numeric conversion is explicit, with `as`:
    val n: i64 = 42;
    val x: f64 = n as f64;

    println(f"{language} {count} {big} {hex} {pi} {x}");
    return 0;
}
```

Overflow, division by zero and out-of-bounds indexing are checked at run
time and panic; `@wrapping` opts into two's-complement wrapping instead.

## Strings

`str` is immutable, UTF-8, and knows its length. `+` builds a new string;
f-strings interpolate with `{expr}`; StringBuilder avoids repeated
copying.

```
fn main() -> i64 {
    val text: str = "the cat saw the dog";
    println(f"len {str_len(text)}, upper {str_to_upper("shout")}");

    val words: Vec<str> = str_split(text, " ");
    var sb: StringBuilder = StringBuilder::new();
    sb.append_str("word lengths:");
    for w in words {
        sb.append_str(" ");
        sb.append_int(str_len(w));
    }
    println(sb.to_str());     // word lengths: 3 3 3 3 3
    return 0;
}
```

## Control flow

`if` and `match` are expressions when used as values.

```
fn abs(x: i64) -> i64 {
    if x < 0 { return 0 - x; }
    return x;
}

fn main() -> i64 {
    var sum: i64 = 0;
    for i in 0..5 { sum = sum + i; }  // 0..5 is 0..4; 0..=5 includes 5

    var v: Vec<i64> = Vec::new();
    v.push(10);
    v.push(20);
    for x in v {                    // walks the Vec element by element
        if x == 20 { continue; }
        println(f"item {x}");
    }

    var n: i64 = 0;
    while n < 3 { n = n + 1; }
    loop {
        n = n + 1;
        if n >= 5 { break; }        // loop + break, as in Rust
    }

    val sign: i64 = if n < 0 { -1 } else { 1 };   // if as a value
    val size: str = match sum {                   // match as a value
        0 => "empty",
        10 => "ten",
        _ => "many",
    };
    println(f"{sign} {size} {abs(-7)}");          // 1 ten 7
    return 0;
}
```

## Structs and methods

Methods live in `impl` blocks and name their receiver. A method without
`self` is called on the type. Structs are copied on assignment.

```
struct Point { x: i64, y: i64 }

impl Point {
    pub fn new(x: i64, y: i64) -> Point {
        return Point { x: x, y: y };
    }
    pub fn dist2(self: Point) -> i64 {
        return self.x * self.x + self.y * self.y;
    }
    // self: &Point borrows read-only, self: &mut Point borrows for
    // writing; plain self: Point takes a copy.
}

fn main() -> i64 {
    val p: Point = Point::new(3, 4);
    println(int_to_str(p.dist2()));   // 25
    var q: Point = p;                 // a copy: changing q leaves p alone
    q.x = 10;
    println(f"{p.x} vs {q.x}");       // 3 vs 10
    return 0;
}
```

Fields and methods without `pub` are private to their module.
`@repr(C)` gives a struct the C layout, `@packed` removes padding.

## Enums, Option and Result

```
enum Shape {
    Circle(i64),
    Rect(i64, i64),
    Dot,
}

fn area(s: Shape) -> i64 {
    match s {
        Shape::Circle(r) => { return 3 * r * r; }
        Shape::Rect(w, h) => { return w * h; }
        Shape::Dot => { return 0; }
    }
}

fn half(n: i64) -> Option<i64> {
    if n % 2 == 0 { return Option::Some(n / 2); }
    return Option::None;
}

fn main() -> i64 {
    println(int_to_str(area(Shape::Rect(3, 4))));   // 12

    val h: i64 = half(10) ?? -1;   // ?? is the value inside, or -1
    val g: i64 = half(7) ?? -1;
    println(f"{h} {g}");           // 5 -1
    return 0;
}
```

A `match` on an enum must cover every variant (or end with `_`).
`Option` and `Result` are ordinary generic enums. Write `Option::None`
in patterns — a bare `None` binds a new variable that matches anything.

## Vec and HashMap

```
fn main() -> i64 {
    var v: Vec<i64> = Vec::new();     // also Vec::filled(n, x)
    v.push(10);
    v.push(20);
    println(f"len {v.len()}, v.get(1) = {v.get(1)}");
    v.set(0, 99);
    // also: pop, insert, remove, sort, reverse, contains, first, last,
    // is_empty, clone, extend, truncate, map, filter, fold, find

    var counts: HashMap<str, i64> = HashMap::new();
    counts.insert("a", 1);
    val seen: i64 = counts.get_or("missing", 0);   // get_or: the default
    // m.get(k) on a missing key gives the zero value, not an Option:
    // prefer get_or, or test m.contains(k) first.
    return 0;
}
```

## Ownership and borrowing

Every value has one owner; assignment copies the structure but shares
the data until either side writes (copy-on-write). Functions borrow with
`&T` and `&mut T`; the checker is on by default.

```
fn total(v: &Vec<i64>) -> i64 {      // borrows read-only
    var s: i64 = 0;
    var i: i64 = 0;
    while i < v.len() { s = s + v.get(i); i = i + 1; }
    return s;
}

fn bump_all(v: &mut Vec<i64>) {      // borrows for writing
    var i: i64 = 0;
    while i < v.len() {
        v.set(i, v.get(i) + 1);
        i = i + 1;
    }
}

fn main() -> i64 {
    var v: Vec<i64> = Vec::new();
    v.push(10);
    v.push(20);
    println(int_to_str(total(&v)));   // 30; v is lent, not given
    bump_all(&mut v);
    println(int_to_str(total(&v)));   // 32

    var a = v;
    a.push(99);   // a is its own Vec: the push copies, v keeps len 2
    return 0;
}
```

What the compiler refuses (these do not compile):

```
// val r: &Vec<i64> = &v;
// v.push(2);            // error: v is borrowed by r
//
// for x in v {
//     v.push(x);        // error: a loop may not change what it walks
// }
```

Lifetimes are inferred in the common cases; stored references, returned
references and references sent to tasks are restricted.

## Generics

```
fn id<T>(x: T) -> T { return x; }

struct Pair<T> { a: T, b: T }

fn swap<T>(p: Pair<T>) -> Pair<T> {
    return Pair { a: p.b, b: p.a };
}

fn main() -> i64 {
    println(int_to_str(id(42)));      // 42
    println(id("text"));              // text
    val p: Pair<i64> = swap(Pair { a: 1, b: 2 });
    println(f"{p.a} {p.b}");          // 2 1
    return 0;
}
```

Generics are monomorphised — one copy per type, no boxing. Type
arguments are inferred; write them when nothing gives them
(`zero::<i64>()`). There are no `where` clauses.

## Caps (interfaces) and trait objects

```
cap Animal {
    fn name(self) -> str;
    fn legs(self) -> i64;
}

struct Dog { age: i64 }

impl Animal for Dog {
    pub fn name(self: Dog) -> str { return "dog"; }
    pub fn legs(self: Dog) -> i64 { return 4; }
}

fn describe(a: dyn Animal) -> str {          // run-time dispatch
    return a.name() + " with " + int_to_str(a.legs()) + " legs";
}

fn legs_of<T: Animal>(a: T) -> i64 {         // compile-time dispatch
    return a.legs();
}

fn main() -> i64 {
    val d = Dog { age: 3 } as dyn Animal;
    println(describe(d));                        // dog with 4 legs
    println(int_to_str(legs_of(Dog { age: 1 })));   // 4
    return 0;
}
```

## Closures and function values

```
fn apply_twice(f: fn(i64) -> i64, x: i64) -> i64 {
    return f(f(x));
}

fn make_adder(n: i64) -> fn(i64) -> i64 {
    return fn(x: i64) -> i64 { return x + n; };
}

fn main() -> i64 {
    val add5 = make_adder(5);         // captures by value
    println(int_to_str(add5(10)));              // 15
    println(int_to_str(apply_twice(add5, 0)));  // 10
    return 0;
}
```

## Effects

Functions infer effects (`IO`, `Net`, `Spawn`, `Alloc`, `Diverge`, ...)
across the call graph. Declaring the set after the return type makes the
compiler check it: `!IO`, `!{IO, Net}`, or `!{}` for none.

```
fn add(a: i64, b: i64) -> i64 !{} {   // pure: no IO, no panic, no alloc
    return a + b;
}

fn check(x: i64) -> i64 !Diverge {    // may panic; must say so
    if x < 0 { panic("negative"); }
    return x;
}

fn main() -> i64 {
    println(int_to_str(add(2, 3)));     // 5
    println(int_to_str(check(5)));      // 5
    return 0;
}
```

A `println` inside `add` is a compile error: its inferred effect `!IO`
is not in the declared `!{}`. Effect checking applies through
higher-order calls per call site.

## Capabilities: who may do IO at all

Effects describe a function; capabilities restrict a program. Write
`with { ... }` on an import and the whole program enters strict mode:

```
use file with { IO, FS };   // grants this program printing and files

fn main() -> i64 {
    val text: str = file_read("app.toml");
    println(int_to_str(str_len(text)));
    return 0;
}
```

Drop `FS` from the grant and `file_read` is a compile error naming the
missing capability and the call path that reaches it. Capabilities are
`IO`, `FS`, `Net`, `Spawn` and `Alloc`. `sandbox { ... }` revokes all of
them in a block and everything it calls. The standard library's database,
shell and HTML sinks take typed `SQLString` / `ShellString` /
`HTMLString`; a plain `str` there is a type error.

## Concurrency

Tasks are lightweight, spawned by function name, joined explicitly:

```
use task;

fn worker(n: i64) -> i64 {
    var total: i64 = 0;
    for i in 1..=n {
        total = total + i;
        task_yield();
    }
    return total;
}

fn main() -> i64 {
    val a = task_go("worker", 10);
    val b = task_go("worker", 100);
    task_run();
    println(int_to_str(task_result(a)));   // 55
    println(int_to_str(task_result(b)));   // 5050
    return 0;
}
```

References cannot be sent to tasks; `@send` marks what may cross.
`TaskScope` joins a group of tasks and propagates their panics.

## Modules

A file can be a module other files `use`:

```
// geometry.fd
module geometry;

pub fn square(x: i64) -> i64 { return x * x; }
```

```
// main.fd
use geometry;

fn main() -> i64 {
    println(int_to_str(square(12)));            // 144
    println(int_to_str(geometry::square(3)));   // 9
    return 0;
}
```

`use geometry;` looks next to the file first, then in the standard
library.

## Checked annotations (a preview)

The compiler proves a growing set of annotations on every build:

```
@crashfree fn clamp(x: i64, lo: i64, hi: i64) -> i64 { ... }
//   no unwrap, unproven division or unchecked arithmetic
@no-alloc fn on_tick(n: i64) -> i64 { ... }   // allocates nothing
@constant_time fn verify(a: u64, b: u64) -> bool { ... }
//   checked on the final machine code, not on the source
```

## Further reading

- [fid-lang.org/docs](https://fid-lang.org/docs) — the language
  reference, standard library and the book-length guide
- [github.com/pledgeandgrow/fid](https://github.com/pledgeandgrow/fid) —
  the compiler, the standard library and the test suite
- The [playground](https://fid-lang.org/playground) runs Fid in the
  browser, no install
