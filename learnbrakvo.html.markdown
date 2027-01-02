---
language: Brakvo
filename: learnbrakvo.brakvo
contributors:
    - ["Israel Requena Arzuaga", "https://github.com/shaseypr"]
---

Brakvo is a programming language that can be written in Spanish or English.
The first line `// brakvo:es` turns on the Spanish keyword set for the file;
without it the same program uses the English keywords (`fn`, `let`, `if`,
`match`, `struct`, `return`).

```brakvo
// brakvo:es
// Comments use // and run to the end of the line.

// A program starts in main. imprimir is print.
publico funcion main() {
    imprimir("Hola, mundo")
}
```

Run it, check it, or format it:

```sh
brakvo ejecutar hola.brakvo
brakvo verificar hola.brakvo
brakvo formatear hola.brakvo --escribir
```

Variables are declared with `sea` (English: `let`). Type annotations are
optional; the checker is gradual.

```brakvo
// brakvo:es
publico funcion main() {
    sea nombre = "Juncos"        // texto (string)
    sea edad = 42                // entero (integer)
    sea precio = 9.99            // decimal (float)

    sea nota: entero = 95        // annotating the type is optional
    imprimir("${nombre} tiene ${edad} años") // interpolation with ${}
}
```

Lists are written with brackets. `agregar` returns a new list, `largo` gives
its length. Maps use braces and string keys; `claves` lists the keys.

```brakvo
// brakvo:es
publico funcion main() {
    sea nums = [3, 1, 2]
    nums = agregar(nums, 4)
    imprimir(largo(nums))        // 4

    sea isla = {"nombre": "Puerto Rico", "pueblo": "Juncos"}
    imprimir("${isla["pueblo"]}, ${isla["nombre"]}")
    imprimir(claves(isla))
}
```

Conditionals use `si` / `sino`, and `segun` (English: `match`) picks by value
with `cuando` (English: `case`).

```brakvo
// brakvo:es
funcion fib(n) {
    si n < 2 { retorna n }
    retorna fib(n - 1) + fib(n - 2)
}

publico funcion main() {
    segun fib(10) {
        cuando 55 { imprimir("fib(10) = 55") }
        sino { imprimir("algo salio mal") }
    }
}
```

`para` loops over an inclusive range with `..=` or over a list.

```brakvo
// brakvo:es
publico funcion main() {
    para i en 1..=3 {
        imprimir("vuelta ${i}")
    }

    sea nums = [3, 1, 2]
    sea total = 0
    para n en nums { total = total + n }
    imprimir("suma = ${total}")
}
```

Structs are declared with `estructura` and built with braces.

```brakvo
// brakvo:es
estructura Persona {
    nombre: texto,
    pueblo: texto,
    edad: entero
}

publico funcion main() {
    sea p: Persona = Persona{nombre: "Israel", pueblo: "Juncos", edad: 42}
    imprimir("${p.nombre} de ${p.pueblo}, ${p.edad} años")
}
```

Errors are handled with `intenta` / `captura`; `falla` raises one.

```brakvo
// brakvo:es
publico funcion main() {
    intenta {
        falla "boom controlado"
    } captura e {
        imprimir("capturado: ${e}")
    }
    imprimir("el programa sigue")
}
```

Tests live in the same file and run with `brakvo probar`.

```brakvo
// brakvo:es
prueba "la suma cuadra" {
    afirma 2 + 2 == 4
}
```

Capabilities (files, network, database, UI) are off by default and fail with a
clear error. The caller turns them on per run:

```sh
brakvo ejecutar app.brakvo --permitir-archivos=./datos
brakvo ejecutar app.brakvo --permitir-red
brakvo ejecutar app.brakvo --permitir-red-local --permitir-ui
```

```brakvo
// brakvo:es
publico funcion main() {
    archivos.escribir("saludo.txt", "Hola, Juncos")
    imprimir(archivos.leer("saludo.txt"))

    bd.abrir("notas")                       // built-in store, not SQLite
    bd.poner("primera", "comprar cafe")
    imprimir(bd.obtener("primera"))
}
```

Compile to a native executable or to WebAssembly:

```sh
brakvo compilar programa.brakvo -o programa
brakvo compilar programa.brakvo --wasm-web -o programa.wasm
```

Where to go next:

- Playground: https://brakvo.pages.dev/
- Source: https://github.com/shaseypr/Brakvo
- Quick guide (Spanish): https://github.com/shaseypr/Brakvo/blob/main/docs/guia.md
