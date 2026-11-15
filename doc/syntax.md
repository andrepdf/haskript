# Syntax Design

## Reserved Symbols

### Keywords
- `case`: used for pattern matching and conditional guards
- `type`: used for defining algebraic data types

### Operators
- `=`: used for declaring variables, functions and matching `case` branches
- `|`: used for separating `type` constructors and `case` branches

## Variable Declaration

```haskript
x = 2;
y = 3
x + y
# result: 5
```

## Function Declaration and Application

```haskript
f x y = x + y;
f 2 3
# result: 5
```

Functions can also be declared locally by wrapping the declaration with
parenthesis. An anonymous function can be declared by using `_` as the function
name, if a name is given, the function can be called inside the arguments being
applied to it.

```haskript
(_ x y = x + y) 2 3
# result: 5

(f x y = x + y) (f 2 3) (f 5 7)
# result: 17
```

## Algebraic Data Types and Pattern Matching

```haskript
type List a { Nil | Cons a (List a) }
Cons 2 (Cons 3 Nil)
# result: Cons 2 (Cons 3 Nil)

sum xs = case xs { Nil = 0 | Cons y ys = y + sum ys }
sum (Cons 2 (Cons 3 Nil))
# result: 5
```

## Conditional Guards

```haskript
let abs x = case { x < 0 = -x | _ = x }
abs (-2)
# result: 2
```
