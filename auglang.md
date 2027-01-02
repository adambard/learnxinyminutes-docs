---
name: AugLang
filename: learnauglang.aug
contributors:
    - ["Augmentation AI Team", "https://github.com/augmentation-ai/auglang"]
---

AugLang is a self-compiled, statically typed systems programming language.
It checks types, explicit effects, and linear ownership at compile time and
emits standalone native executables with zero runtime dependencies (direct
zero-libc Linux x86-64 ELFs, 16 KiB page-aligned Android AArch64 static
ELFs, and hardened C11 PIE binaries).

Read more at the [official repository][repo].

```aug
# Declare the module first, then imports before declarations.
module example
import std.vec
import std.math

# Core primitive types: Int, Bool, Str, Bytes, Unit.
# Collections include List[T] and alternating key/value maps in std.map.

# Schemas group named fields and support type parameters.
schema Bounds[T]
  lower: T
  upper: T
end

# Functions declare parameter types, return type, and compile-time effects.
# Blocks close with `end`. Constraints such as `Ord` bound type parameters.
fn maximum[T: Ord](left: T, right: T) -> T effect[Pure]
  if left > right
    return left
  end
  return right
end

# Built-in unit tests declare effects and run via `auglang test file.aug`.
fn twice(x: Int) -> Int effect[Pure]
  return x * 2
end

test "double" effect[Pure]
  assert twice(21) == 42
end

# Local `fn` expressions can capture outer bindings.
fn main() -> Int effect[Pure]
  let limits = Bounds[Int] { lower: 0, upper: 42 }
  let offset = vec_sum([10, 20, 7])
  let step = fn(n: Int) -> Int effect[Pure]
    return math_clamp(offset + n, limits.lower, limits.upper)
  end
  return maximum[Int](step(6), step(1))
end

# Mutable bindings and while loops use `let mut` and `end`.
fn count_to(limit: Int) -> Int effect[Pure]
  let mut i = 0
  while i < limit
    i = i + 1
  end
  return i
end

# Linear ownership: prefix `1` requires consuming the resource once
# on every branch (returning Err alone leaves it unconsumed).
fn deploy(
  1 lock: LockToken,
  cfg: Scoped[Prod] Bytes,
  force_rollback: Bool
) -> Result[Unit, Str] effect[Mutate]
  if is_healthy(cfg) && !force_rollback
    let _ = release_lock(lock)
    return Ok(unit)
  else
    let _ = hold_on_rollback(lock)
    return Err("unhealthy")
  end
end
```

## Compile and Test

```sh
# Run unit tests and execute a function directly
auglang test demo.aug
auglang run demo.aug --fn main

# Build direct zero-libc x86-64 ELF or hardened C11 PIE
auglang build demo.aug --backend x64-elf --opt 3 -o direct
auglang build demo.aug --backend c11 --opt 3 -o hosted

# Export a C-callable static library and generated header
auglang build demo.aug --emit staticlib -o libdemo.a \
  --emit-header demo.h --exports twice
```

## Further Reading

- [AugLang Repository][repo]
- [Language Guide][guide]
- [Core Specification][spec]
- [Standard Library Reference][stdlib]

[repo]: https://github.com/augmentation-ai/auglang
[guide]: https://github.com/augmentation-ai/auglang/blob/master/docs/LANGUAGE-GUIDE.md
[spec]: https://github.com/augmentation-ai/auglang/blob/master/SPEC.md
[stdlib]: https://github.com/augmentation-ai/auglang/blob/master/docs/STDLIB-REFERENCE.md
