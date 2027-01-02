---
name: Brakvo
filename: learnbrakvo.brakvo
contributors:
  - ["Israel Requena Arzuaga", "https://github.com/shaseypr"]
---

Brakvo is a small language created in Juncos, Puerto Rico, that you can write
in Spanish or English. Programs run in a sandbox by default (no files, no
network, no shell) and compile to a native binary or to WebAssembly.

```brakvo
// brakvo:es
// This header switches the keywords to Spanish.
publico funcion main() {
    imprimir("Hola, Puerto Rico")
}
```

Without the `// brakvo:es` header, the keywords are English:

```brakvo
pub fn main() {
    print("Hello")
}
```

```sh
brakvo ejecutar hola.brakvo          # run
brakvo verificar hola.brakvo         # syntax and gradual types
brakvo formatear hola.brakvo --escribir
brakvo compilar hola.brakvo -o hola  # native binary
brakvo compilar hola.brakvo --wasm -o hola.wasm  # WASI
```

```
// Comments start with two slashes.
// There are no block comments.
```

```brakvo
// brakvo:es
// Values
sea n = 42          // let
sea precio = 9.99
sea listo = verdadero   // true; falso is false
sea nada = nulo         // null
```

Each snippet below starts with the `// brakvo:es` header, so its keywords are
Spanish.

Types are optional and checked gradually: `texto` (string), `entero`,
`decimal`, `booleano`, `lista`, `mapa`, `cualquiera`, or a struct name.

```brakvo
// brakvo:es
sea nota: entero = 95
// sea nota: entero = "texto"  // verificar catches this
```

Strings interpolate with `${...}`, and the same quotes nest inside it:

```brakvo
// brakvo:es
sea pueblo = "Juncos"
imprimir("Saludo desde ${pueblo}")
```

Arithmetic, comparison and logic use the usual operators:

```brakvo
// brakvo:es
sea total = 2 + 3 * 4      // 14
sea igual = total == 14    // true
sea resto = total % 5      // 4
sea ambos = igual && resto == 4
```

`si` / `sino` / `sino si` for conditionals (`if` / `else if` / `else`):

```brakvo
// brakvo:es
publico funcion main() {
    para i en 1..=15 {
        si i % 15 == 0 { imprimir("FizzBuzz") }
        sino si i % 3 == 0 { imprimir("Fizz") }
        sino si i % 5 == 0 { imprimir("Buzz") }
        sino { imprimir(i) }
    }
}
```

`segun` is the Spanish `switch` (`match` in English mode), and `cuando` is
`case`:

```brakvo
// brakvo:es
publico funcion main() {
    sea pueblo = "Juncos"
    segun pueblo {
        cuando "Juncos" { imprimir("saludos del este") }
        cuando "Humacao", "Las Piedras" { imprimir("saludos vecino") }
        sino { imprimir("hola") }
    }
}
```

Loops: `para x en ...` walks ranges, lists and maps; `mientras` is `while`;
`romper` breaks and `continua` continues.

```brakvo
// brakvo:es
publico funcion main() {
    para i en 0..5 { imprimir(i) }      // 0 1 2 3 4
    para i en 0..=5 { imprimir(i) }     // 0 1 2 3 4 5
    sea nums = [3, 1, 2]
    para n en nums { imprimir(n) }
    sea i = 0
    mientras i < 3 {
        i = i + 1
        si i == 2 { continua }
        imprimir(i)
    }
}
```

Functions use `funcion` and `retorna` (`fn` and `return` in English mode).
Recursion works, and closures are plain functions too:

```brakvo
// brakvo:es
funcion fib(n) {
    si n < 2 { retorna n }
    retorna fib(n - 1) + fib(n - 2)
}
publico funcion main() {
    imprimir(fib(10))                  // 55
    sea mayores = listas.filtrar(
        [1, 2, 3, 4],
        funcion(n) { retorna n > 2 }
    )
    imprimir(mayores)                  // [3, 4]
}
```

Lists are written with brackets and maps with braces. `agregar` appends,
`largo` counts, `claves` lists the keys of a map:

```brakvo
// brakvo:es
publico funcion main() {
    sea nums = [3, 1, 2]
    nums = agregar(nums, 4)
    sea isla = {"nombre": "Puerto Rico", "pueblo": "Juncos"}
    imprimir("${isla["pueblo"]}, ${largo(nums)} numeros")
}
```

Structs are declared with `estructura` and built by naming the fields:

```brakvo
// brakvo:es
estructura Persona {
    nombre: texto,
    pueblo: texto,
    edad: entero
}
publico funcion main() {
    sea p = Persona{nombre: "Israel", pueblo: "Juncos", edad: 42}
    imprimir("${p.nombre} de ${p.pueblo}, ${p.edad} años")
}
```

`falla` raises an error, `intenta` / `captura` handle it, and `afirma`
asserts:

```brakvo
// brakvo:es
funcion revisa(i) {
    si i < 0 { falla "negativo" }
    retorna i
}
publico funcion main() {
    intenta {
        imprimir(revisa(-1))
    } captura e {
        imprimir("error: ${e}")        // error: negativo
    }
    afirma 2 + 2 == 4
}
```

Tests live in the same file: `prueba "nombre" { ... }`, run with
`brakvo probar archivo.brakvo`.

```brakvo
// brakvo:es
prueba "suma" {
    afirma 2 + 2 == 4
}
```

Libraries are loaded with `usar`, and their names change with the language
mode (`usar "estadistica"` or `use "stats"`):

```brakvo
// brakvo:es
usar "estadistica"
sea notas = [95, 80, 80, 70]
imprimir(estadistica.resumen(notas).promedio)
```

Capabilities are off by default. `archivos`, `http`, `bd` and `ui` fail with
a clear error until you pass the flag on the command line:

```sh
brakvo ejecutar app.brakvo --permitir-archivos=./datos
brakvo ejecutar app.brakvo --permitir-red
brakvo ejecutar app.brakvo --permitir-ui
```

```brakvo
// brakvo:es
publico funcion main() {
    archivos.escribir("saludo.txt", "Hola, Juncos")
    imprimir(archivos.leer("saludo.txt"))
}
```

- Repository: <https://github.com/shaseypr/Brakvo>
- Playground: <https://brakvo.pages.dev/>
- MIT licensed since January 1, 2027
