---
name: Koji
contributors:
    - ["Felipe Coletti", "https://github.com/felipe-coletti"]
filename: learnkoji.kj
---

Koji is a strongly and statically typed language that compiles to native code.
It has no null, no exceptions and no garbage collector: missing values and
failures are part of the types, so the compiler won't let you forget them.
There is one style for all code, enforced by `kojic fmt`.

The compiler is written in Koji and generates executables for Linux, macOS and
Windows without LLVM. Download it from the
[releases](https://github.com/koji-language/koji/releases), then run a file:

```sh
kojic run learnkoji.kj
kojic test learnkoji.kj
```

```text
# Comments start with a hash. Koji has no block comments.

# A comment right above a declaration documents it:
# editors show it wherever the name is used.

###########################################
## 1. Variables and primitive types
###########################################

# Every variable is declared with `immut` (never changes) or `mut`.
immut name = 'Koji' # string, inferred
immut year: int = 2025 # 64-bit integer, annotated
mut count = 0 # can change

count += 1

# A number with a point is a `decimal`: exact, as on paper.
print(0.1 + 0.2) # 0.3

# `float` is the binary floating point of the processor.
# The two never mix: convert with float(x) or decimal(x).
immut ratio: float = float(0.5)
print(decimal(ratio) + 1.5) # 2

immut ready: boolean = true
immut initial: char = 'K'

# Strings use single or double quotes; backticks interpolate.
print(`${name} appeared in ${year}, ready: ${ready}, ${initial}`)

# Converting text to a number can fail, so it gives a Result (see below).
print(int('42')) # Ok(42)
print(int('abc')) # Err(InvalidNumber('abc'))

###########################################
## 2. Collections
###########################################

# Lists hold items of one type. Values are copied on assignment.
mut numbers: int[] = [3, 1, 2]
numbers.push(4)
numbers.sort()
print(numbers, numbers.length(), numbers[1..3]) # [1, 2, 3, 4] 4 [2, 3]

immut original = [1, 2]
mut copy = original
copy.push(3)
print(original, copy) # [1, 2] [1, 2, 3]

# Maps keep the order in which keys were added.
mut ages: Map[string, int] = ['Ana': 30, 'Bia': 25]
ages['Carl'] = 41
print(ages['Ana'], ages.get('Dan'), 'Bia' in ages) # 30 None true

# Sets hold items without repetition.
mut seen: Set[string] = Set.from(['a', 'b', 'a'])
seen.add('c')
print(seen) # Set(['a', 'b', 'c'])

###########################################
## 3. Control flow
###########################################

# Conditions go in parentheses. There is no `else if`: use `match`.
if (count > 0) {
    print('positive')
} else {
    print('zero')
}

# `if` is also an expression.
immut label = if (count > 0) { 'some' } else { 'none' }
print(label)

for i in range(3) { # 0, 1, 2
    print(i)
}

for item in numbers {
    print(item)
}

while (count < 3) {
    count += 1
}

# `match` with guards replaces else-if chains.
immut size = match (numbers.length()) {
    0 => 'empty'
    n if (n < 3) => 'small'
    _ => 'large'
}

print(size) # large

###########################################
## 4. Functions
###########################################

function add(a: int, b: int): int {
    return a + b
}

# Anonymous functions; the return type is inferred.
immut double = (x: int) => x * 2
print(add(1, double(2))) # 5

# Parameters are read-only. Functions can take functions.
function twice(f: (int) => int, x: int): int {
    return f(f(x))
}

print(twice((x) => x + 1, 5)) # 7

# Generic functions take type parameters in brackets.
function first[T](items: T[]): Option[T] {
    if (items.length() == 0) {
        return None
    }

    return Some(items[0])
}

print(first(['a', 'b'])) # Some('a')

###########################################
## 5. Types
###########################################

# Shape types have named fields. They are nominal.
type Person = {
    name: string
    age: int
}

# Methods take `self` as the first parameter.
function Person.greet(self): string {
    return `Hello, I'm ${self.name}!`
}

immut ana: Person = { name: 'Ana', age: 30 }
print(ana.greet())

# Sum types: a value is one of a fixed set of variants.
type Shape = {
    Circle(radius: decimal)
    Rectangle(width: decimal, height: decimal)
}

# `match` must handle every variant: adding one to Shape
# makes this function a compile error until it handles it.
function area(shape: Shape): decimal {
    match (shape) {
        Circle(radius) => 3.14 * radius * radius
        Rectangle(width, height) => width * height
    }
}

print(area(Rectangle(2, 3))) # 6

###########################################
## 6. No null, no exceptions
###########################################

# A value that may be missing is an Option: Some(value) or None.
immut found: Option[int] = ages.get('Ana')

match (found) {
    Some(age) => print(`Ana is ${age}`)
    None => print('no Ana')
}

# A failure is a Result: Ok(value) or Err(error).
# `?` gives the Ok value or returns the Err from the function.
function half(text: string): Result[int, ParseError] {
    immut n = int(text)?
    return Ok(n / 2)
}

print(half('10')) # Ok(5)
print(half('ten')) # Err(InvalidNumber('ten'))

# Bugs, like an index out of range or panic('...'), stop the program.
# A panic cannot be caught.

###########################################
## 7. Modules and the standard library
###########################################

import json

match (json.parse('{"name": "Koji", "year": 2025}')) {
    Ok(data) => print(json.stringify(data))
    Err(error) => print(error)
}

###########################################
## 8. Tests
###########################################

# Tests live next to the code. `kojic test` runs them;
# `kojic run` and `kojic build` leave them out.
test 'add' {
    assert(add(2, 2) == 4)
}
```

## Further reading

* [Official website](https://koji-lang.dev)
* [Documentation](https://koji-lang.dev/docs/)
* [Playground](https://koji-lang.dev/playground.html)
* [Source code](https://github.com/koji-language/koji)
