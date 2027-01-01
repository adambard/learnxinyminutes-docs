---
contributors:
    - ["Philippe Vlérick", "https://github.com/pvlerick"]
    - ["Kiwimoe", "https://github.com/kiwimoe"]
translators:
    - ["Hafenlabs", "https://github.com/Hafenlabs-de"]
filename: learntypescript-de.ts
---

TypeScript ist eine Sprache, die die Entwicklung großer, in JavaScript
geschriebener Anwendungen erleichtern soll. TypeScript ergänzt JavaScript um
verbreitete Konzepte wie Klassen, Module, Interfaces, Generics und (optionale)
statische Typisierung. Die Sprache ist eine Obermenge von JavaScript: Jeder
JavaScript-Code ist gültiger TypeScript-Code, deshalb lässt sie sich
problemlos in jedes Projekt einbinden. Der TypeScript-Compiler erzeugt
JavaScript.

Dieser Artikel behandelt nur die zusätzliche Syntax von TypeScript, nicht die
von [JavaScript](../javascript/).

Den TypeScript-Compiler kannst du im
[Playground](https://www.typescriptlang.org/play) ausprobieren. Dort kannst du
Code schreiben, bekommst Autovervollständigung und siehst direkt das erzeugte
JavaScript.

```ts
// Es gibt 3 grundlegende Typen in TypeScript
let isDone: boolean = false;
let lines: number = 42;
let name: string = "Anders";

// Wenn sich der Typ aus einem expliziten Literal ergibt, kannst du die
// Typannotation aber auch weglassen
let isDone = false;
let lines = 42;
let name = "Anders";

// Lässt sich der Typ nicht bestimmen, gibt es den Typ "any"
let notSure: any = 4;
notSure = "vielleicht doch ein String";
notSure = false; // in Ordnung, jetzt eindeutig ein Boolean

// Konstanten werden mit dem Schlüsselwort const deklariert
const numLivesForCat = 9;
numLivesForCat = 1; // Fehler

// Für Sammlungen gibt es typisierte Arrays und generische Arrays
let list: number[] = [1, 2, 3];
// Alternativ mit dem generischen Array-Typ
let list: Array<number> = [1, 2, 3];

// Für Aufzählungen:
enum Color { Red, Green, Blue };
let c: Color = Color.Green;
console.log(Color[c]); // "Green"

// Und schließlich steht "void" für den Sonderfall einer Funktion ohne
// Rückgabewert
function bigHorribleAlert(): void {
  alert("Ich bin ein kleines, nerviges Fenster!");
}

// Funktionen sind First-Class-Objekte, unterstützen die Lambda-Syntax mit
// "Fat Arrow" und nutzen Typinferenz

// Die folgenden Zeilen sind gleichwertig: Der Compiler leitet dieselbe Signatur
// ab und erzeugt dasselbe JavaScript
let f1 = function (i: number): number { return i * i; }
// Rückgabetyp abgeleitet
let f2 = function (i: number) { return i * i; }
// "Fat Arrow"-Syntax
let f3 = (i: number): number => { return i * i; }
// "Fat Arrow"-Syntax mit abgeleitetem Rückgabetyp
let f4 = (i: number) => { return i * i; }
// "Fat Arrow"-Syntax mit abgeleitetem Rückgabetyp; ohne geschweifte Klammern
// ist kein return nötig
let f5 = (i: number) => i * i;

// Funktionen können mehr als einen Typ annehmen
function f6(i: string | number): void {
  console.log("Der Wert war " + i);
}

// Interfaces sind strukturell: Alles, was die Eigenschaften besitzt, erfüllt
// das Interface
interface Person {
  name: string;
  // Optionale Eigenschaften werden mit "?" gekennzeichnet
  age?: number;
  // Und natürlich Funktionen
  move(): void;
}

// Objekt, das das Interface "Person" implementiert
// Es kann als Person behandelt werden, weil es die Eigenschaften name und move
// hat
let p: Person = { name: "Bobby", move: () => { } };
// Objekte mit der optionalen Eigenschaft:
let validPerson: Person = { name: "Bobby", age: 42, move: () => { } };
// Keine Person, weil age keine Zahl ist
let invalidPerson: Person = { name: "Bobby", age: true };

// Interfaces können auch einen Funktionstyp beschreiben
interface SearchFunc {
  (source: string, subString: string): boolean;
}
// Nur die Typen der Parameter zählen, die Namen sind unwichtig.
let mySearch: SearchFunc;
mySearch = function (src: string, sub: string) {
  return src.search(sub) != -1;
}

// Klassen - Member sind standardmäßig public
class Point {
  // Eigenschaften
  x: number;

  // Konstruktor - die Schlüsselwörter public/private erzeugen hier den
  // Boilerplate-Code für die Eigenschaft und deren Initialisierung im
  // Konstruktor.
  // In diesem Beispiel wird "y" genauso definiert wie "x", nur mit weniger
  // Code. Standardwerte werden ebenfalls unterstützt

  constructor(x: number, public y: number = 0) {
    this.x = x;
  }

  // Funktionen
  dist(): number { return Math.sqrt(this.x * this.x + this.y * this.y); }

  // Statische Member
  static origin = new Point(0, 0);
}

// Klassen können ausdrücklich als Implementierung eines Interfaces
// gekennzeichnet werden. Fehlende Eigenschaften führen dann zu einem Fehler
// beim Kompilieren.
class PointPerson implements Person {
    name: string
    move() {}
}

let p1 = new Point(10, 20);
let p2 = new Point(25); // y ist 0

// Vererbung
class Point3D extends Point {
  constructor(x: number, y: number, public z: number = 0) {
    super(x, y); // Der Aufruf des Konstruktors der Oberklasse ist Pflicht
  }

  // Überschreiben
  dist(): number {
    let d = super.dist();
    return Math.sqrt(d * d + this.z * this.z);
  }
}

// Module, "." kann als Trennzeichen für Untermodule dienen
module Geometry {
  export class Square {
    constructor(public sideLength: number = 0) {
    }
    area() {
      return Math.pow(this.sideLength, 2);
    }
  }
}

let s1 = new Geometry.Square(5);

// Lokaler Alias für ein Modul
import G = Geometry;

let s2 = new G.Square(10);

// Generics
// Klassen
class Tuple<T1, T2> {
  constructor(public item1: T1, public item2: T2) {
  }
}

// Interfaces
interface Pair<T> {
  item1: T;
  item2: T;
}

// Und Funktionen
let pairToTuple = function <T>(p: Pair<T>) {
  return new Tuple(p.item1, p.item2);
};

let tuple = pairToTuple({ item1: "hallo", item2: "Welt" });

// Verweis auf eine Definitionsdatei einbinden:
/// <reference path="jquery.d.ts" />

// Template-Strings (Strings mit Backticks)
// String-Interpolation mit Template-Strings
let name = 'Tyrone';
let greeting = `Hallo ${name}, wie geht's?`
// Mehrzeilige Strings mit Template-Strings
let multiline = `Das ist ein Beispiel
für einen mehrzeiligen String`;

// READONLY: neu in TypeScript 3.1
interface Person {
  readonly name: string;
  readonly age: number;
}

var p1: Person = { name: "Tyrone", age: 42 };
p1.age = 25; // Fehler, p1.age ist schreibgeschützt

var p2 = { name: "John", age: 60 };
var p3: Person = p2; // In Ordnung, schreibgeschützter Alias für p2
p3.age = 35; // Fehler, p3.age ist schreibgeschützt
p2.age = 45; // In Ordnung, ändert wegen des Alias aber auch p3.age

class Car {
  readonly make: string;
  readonly model: string;
  readonly year = 2018;

  constructor() {
    this.make = "Unknown Make"; // Zuweisung im Konstruktor erlaubt
    this.model = "Unknown Model"; // Zuweisung im Konstruktor erlaubt
  }
}

let numbers: Array<number> = [0, 1, 2, 3, 4];
let moreNumbers: ReadonlyArray<number> = numbers;
moreNumbers[5] = 5; // Fehler, Elemente sind schreibgeschützt
moreNumbers.push(5); // Fehler, keine push-Methode (sie verändert das Array)
moreNumbers.length = 3; // Fehler, length ist schreibgeschützt
numbers = moreNumbers; // Fehler, die verändernden Methoden fehlen

// Tagged Union Types, um einen Zustand mit mehreren möglichen Formen zu
// modellieren
type State =
  | { type: "loading" }
  | { type: "success", value: number }
  | { type: "error", message: string };

declare const state: State;
if (state.type === "success") {
  console.log(state.value);
} else if (state.type === "error") {
  console.error(state.message);
}

// Template Literal Types
// Damit lassen sich komplexe String-Typen bilden
type OrderSize = "regular" | "large";
type OrderItem = "Espresso" | "Cappuccino";
type Order = `A ${OrderSize} ${OrderItem}`;

let order1: Order = "A regular Cappuccino";
let order2: Order = "A large Espresso";
let order3: Order = "A small Espresso"; // Fehler

// Iteratoren und Generatoren

// for..of-Anweisung
// durchläuft die Werte des Objekts
let arrayOfAnyType = [1, "string", false];
for (const val of arrayOfAnyType) {
    console.log(val); // 1, "string", false
}

let list = [4, 5, 6];
for (const i of list) {
   console.log(i); // 4, 5, 6
}

// for..in-Anweisung
// durchläuft die Schlüssel des Objekts
for (const i in list) {
   console.log(i); // "0", "1", "2"
}

// Typzusicherung (Type Assertion)

let foo = {} // foo als leeres Objekt anlegen
foo.bar = 123 // Fehler: Eigenschaft 'bar' existiert nicht auf `{}`
foo.baz = 'hello world' // Fehler: Eigenschaft 'baz' existiert nicht auf `{}`

// Weil der abgeleitete Typ von foo `{}` ist (ein Objekt ohne Eigenschaften),
// darfst du bar und baz nicht hinzufügen. Mit einer Typzusicherung geht
// Folgendes durch:

interface Foo {
  bar: number;
  baz: string;
}

let foo = {} as Foo; // Hier steht die Typzusicherung
foo.bar = 123;
foo.baz = 'hello world'
```

## Weiterführende Links

* [Offizielle TypeScript-Website](https://www.typescriptlang.org/)
* [Quellcode auf GitHub](https://github.com/microsoft/TypeScript)
* [Learn TypeScript](https://learntypescript.dev/) (englisch)
