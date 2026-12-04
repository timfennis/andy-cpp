# Range

A range is the `Int`s from one number to another. `a..b` stops before `b`, and `a..=b` includes it:

```ndc
print([x for x in 1..4]);   // [1,2,3]
print([x for x in 1..=4]);  // [1,2,3,4]
```

A range without an end, `a..`, goes on counting until you stop the loop:

```ndc
for n in (10..) {
    if n * n > 200 {
        print(n);  // 15
        break;
    }
}
```

`map`, `filter` and the like give a [lazy sequence](./lazy.md) for a range without an end.

## Counting in steps and backwards

`step_by` gives every so many numbers of a range, starting with its first, and `reversed` gives them in the opposite order. Both give a range:

```ndc
print([x for x in (0..20).step_by(5)]);  // [0,5,10,15]
print([x for x in reversed(0..5)]);      // [4,3,2,1,0]

for n in (1..).step_by(100) {
    if n > 250 {
        break;
    }
    print(n);  // 1 101 201
}
```

The step is at least 1, so you count down with `reversed`. The order of the two matters: `reversed(r).step_by(3)` starts from the last number of `r`, and `reversed(r.step_by(3))` from the last one the steps reach:

```ndc
print([x for x in reversed(0..11).step_by(3)]);    // [10,7,4,1]
print([x for x in reversed((0..11).step_by(3))]);  // [9,6,3,0]
```

A range whose start is after its end, like `10..0`, is empty; write `reversed(0..=10)` to count down from 10.

## A range is a value

Looping over a range doesn't use it up, so you can keep one in a variable and use it as often as you like:

```ndc
let digits = 0..10;
print([d for d in digits].sum());  // 45
print([d for d in digits].sum());  // 45
```

Asking whether a number is in a range, or how many numbers it holds, doesn't loop over it:

```ndc
let valid = 1..=12;
print(7 in valid, 13 in valid);  // true false
print(len(valid));               // 12

let even = (0..100).step_by(2);
print(42 in even, len(even));    // true 50
```

Two ranges are equal when they hold the same numbers, and a range can be a map key:

```ndc
print((1..=3) == (1..4));  // true

let names = %{1..=3: "low", 4..=6: "high"};
print(names[1..4]);  // low
```

Ranges also select a part of a list or string; see [slices](../../snippets/slices.md).
