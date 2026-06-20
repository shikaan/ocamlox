# Structs

This is the first major divergence from the syntax in the book. We don't want to
build an OOP language, but we want to support "bags of data" a la structs in C.

## Constraints

1. structs will have no methods
2. structs are a type declaration
3. Like all other values, structs are _immutable_

## Operations

* Declaration
* Instantiation
* Access
* Update (which is a re-create)

# Syntax

## Declaration

The following declaration makes Point available in the current scope.
Declarations can be nested in blocks and will be scoped accordingly.

```
struct Point { x, y };
```

Very uncontroversial: it does not clash with other syntax, it's clean.

## Instantiation

### Pythonesque

```
var x = Point(1,2);
```

#### Multiple params

It gets ugly when you have many params.

```
struct Cell { row, col };

var cell = Cell(0,1); // what's the row? what's the col?
```

#### Clash: function call 

Mistaking a function call and an instantiation can only be caught at runtime

```
struct sum { a, b };

var x = sum(1,2); // is this a sum or a function?
```
for a dynamic language, is probably fine though.

### C-like

```
var x = Point { 1, 2 };
```

#### Multiple params
Same as above.

#### Clash: blocks
The following, contrived, example should explain the clash
```
struct is_true { x };

if is_true { 1 } // is the latter a block or an instantiation?
```

It could work with a Zig, Clojure like approach like

```
var x = Point.{ 1, 2 }; // or Point#{ 1, 2 };
```
When there is a sigil, there is no ambiguity. `.{` / `#{` is the operator.

The `.{` form was discarded: the scanner already splits `.` into `Dot`/`..`
(`Range`), and field access wants a bare `.` (`p.x`). Overloading `.` again for
`.{` is avoidable noise. `#{` is a free sigil with none of that baggage.

### new

```
var x = new Point(1,2);
```

#### Multiple Parameters
Same as above.

#### Verbose
It's verbose, but comes with no clashes. A bit old-fasahioned.

### Named parameters

The multiple parameter problem could be solved with named parameters in any of
the above.

```
var x = Point#{ x = 1, y = 2 };
var x = new Point (x=1, y=2);
```

#### Verbose
There is a lot to type...

## Update

```
var p = Point #{ x: 2, y: 3 };
var another = p with #{ x: 3 };
```

## Access

```
var p = Point #{ x: 2, y: 3 };
var c = p.x; // 2
```

# Decision

Use `#{ field: val }` named-field blocks for both instantiation and update, plus
`.` for access. Declaration stays sigil-free.

```
struct Point { x, y };
var p = Point #{ x: 1, y: 2 };
var q = p with #{ x: 9 };
var c = p.x;
```

A `#{ ... }` block is one production used in two positions: after a type
(`Point #{...}`) and after `with` (`p with #{...}`). Same parser and interpreter
helper for both. Instantiation and update are the same idea, not two syntaxes.

## Why

* **Bloat** is moderate but amortized: one `#{` token, one `with` keyword, one
  field-list rule, reused across literal, update, and (later) named args.
* **Ambiguity** is zero: the sigil means `{` is never a block, killing the
  `if cond { ... }` clash that sinks the bare C-like form.
* **Fit** is small: `#{` and `with` slot into the existing postfix loop next to
  `(` and `.` (free chaining); `:` reuses the existing `Colon` token; struct
  declaration binds a type value into the current scope like any other.

## Rejected

* **Pythonesque `Point(1,2)`** — zero new syntax, but positional, and pairs a
  call-shaped literal with a named-block update. Two unrelated syntaxes for one
  feature; immutable structs make `with` mandatory, so this inconsistency is not
  deferrable.
* **C-like `Point { 1, 2 }`** — clashes head-on with `if cond { block }`. Forces
  a no-struct-literals-in-conditions carve-out. Worst fit.
* **`new Point(1,2)`** — unambiguous but verbose, and reserves a keyword for no
  structural gain over the chosen form.
* **`.{` sigil** — overloads `.`, which the scanner already splits into
  `Dot`/`Range` and which access reuses (`p.x`). `#{` is a free sigil.

## Constraints adopted

* Fields are named with `:` (reuses `Colon`, no clash with `=` assignment).
* The sigil earns its place only where it kills ambiguity. Declaration is
  keyword-led and unambiguous, so it takes plain `{ x, y }` — no `#`.
* Bare `#{...}` (no type, not after `with`) is illegal — structs stay nominal.
