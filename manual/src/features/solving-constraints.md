# Solving constraints

Some puzzles are easier to describe than to solve: "find two numbers that add
up to 10, where the second is bigger than the first and the first is more than
3". Andy C++ can hand a description like that to [Z3](https://github.com/Z3Prover/z3),
a solver that finds values that make it true.

> **Note:** This works in the `ndc` command-line program, which needs the
> `z3` program installed (`apt install z3`, `brew install z3`, or a release
> from the Z3 page). The playground in this manual can't run these examples.

### Variables and constraints

`int_var("x")` makes a symbolic integer: a stand-in for a number you don't know
yet. Arithmetic and comparisons on it don't compute anything; they build up a
description, and a comparison gives a constraint. `solve` takes a list of
constraints and finds values that make all of them true:

```ndc,norun
let x = int_var("x");
let y = int_var("y");
let model = solve([x + y == 10, x > 3, y > x]).unwrap;
print(model[x], model[y]);  // 4 6
```

`solve` returns an `Option`: `None` when no values can make every constraint
true. Its result, a model, gives the value of a variable when you index it with
the variable, as `model[x]` does, and works the same for anything built from
the variables:

```ndc,norun
let x = int_var("x");
print(solve([x > 5, x < 3]));  // None
let model = solve([x * x == 49, x < 0]).unwrap;
print(model[x], model[x * 2 + 1]);  // -7 -13
```

Printing a symbolic value shows the description it holds:

```ndc,norun
let x = int_var("x");
print(x * 2 + 1 > 0);  // (> (+ (* x 2) 1) 0)
```

### Combining constraints

Each item of the list `solve` takes is a constraint that has to hold, so the
easiest way to combine constraints is to put them in the list. To combine them
into one, use `all` and `any`, or the operators `&` (and), `|` (or) and `!`
(not). `and` and `or` don't work here, as they decide whether to look at their
right side while the program runs. `&` and `|` bind more tightly than
comparisons, so put brackets around the comparisons they combine:

```ndc,norun
let x = int_var("x");
let digit = (x >= 0) & (x <= 9);
let model = solve([digit, any([x == 3, x == 12])]).unwrap;
print(model[x]);  // 3
```

`int_vars("d", 3)` makes a list of variables at once, and `distinct` says no two
of them are equal. This solves the classic puzzle SEND + MORE = MONEY, where
each letter is a different digit:

```ndc,norun
let letters = int_vars("l", 8);
let [s, e, n, d, m, o, r, y] = letters;
let constraints = [
    distinct(letters),
    s > 0,
    m > 0,
    1000 * s + 100 * e + 10 * n + d + 1000 * m + 100 * o + 10 * r + e
        == 10000 * m + 1000 * o + 100 * n + 10 * e + y,
];
for letter in letters {
    constraints.push(letter >= 0);
    constraints.push(letter <= 9);
}
let model = solve(constraints).unwrap;
print(letters.map(fn(letter) => model[letter]));  // [9,5,6,7,1,0,8,2]
```

### The best solution

`minimize` and `maximize` find the model where a value is as small or as large
as it can be:

```ndc,norun
let x = int_var("x");
let y = int_var("y");
let best = minimize(x + 2 * y, [x >= 0, y >= 1, x + y >= 7]).unwrap;
print(best[x], best[y]);  // 6 1
```

### Other kinds of values

Besides `int_var`, there are `bool_var` for a symbolic boolean and `real_var` for
a symbolic real number. Reals are exact fractions, so their values come back as
a `Number`:

```ndc,norun
let a = real_var("a");
let model = solve([3 * a == 1]).unwrap;
print(model[a]);  // 1/3
```

### Finding the conflict

When constraints can't all hold, `unsat_core` tells you which of them conflict:
it gives the positions of a few constraints that can't hold together, or an
empty list when they all can:

```ndc,norun
let x = int_var("x");
let y = int_var("y");
print(unsat_core([x > 0, y == 2 * x, x < 100, y == 7]));  // [1,3]
```
