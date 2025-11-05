# A Functional Programming Language

This is a very simple functional programming language written in Haskell. It uses a backtracking recursive descent parser. It can currently only be run in the provided REPL.

## Building

You should be able to compile it with either `stack build` or `cabal build`.

## Features

It supports basic math operations, functions as parameters, and pattern-matching.

## Examples

```
> fact(0) = 1  
> fact(n) = n * fact(n - 1)
> fact(5)
120
```

```
> compose(f, g, x) = f(g(x))
> square(x) = x * x
> plus2(x) = x + 2
> compose(square, plus2, 9)
121
> compose(plus2, square, 9)
83
```

```
> weird(0, x) = x / 2
> weird(x, 0) = 2 * x
> weird(x, y) = x + y
> weird(0, 4)
2
> weird(4, 0)
8
> weird(5, 6)
11
```
