Use ranges to slice lists. Ranges can be inclusive or exclusive. Negative indices count from the end of the list.

```ndc
let my_list = [0, 10, 20, 30, 40, 50, 60, 70, 80, 90, 100];

// Exclusive range: 3 to 6 (does not include index 6)
print(my_list[3..6]);    // [30,40,50]

// Inclusive range: 3 to 6 (includes index 6)
print(my_list[3..=6]);   // [30,40,50,60]

// Negative indices: Counting from the end of the list
print(my_list[-3..-1]);  // [80,90]
```

A range whose start lands after its end (for example `my_list[6..3]`) is out of
bounds and raises an error rather than returning a reversed or empty slice. This
holds for lists, strings, tuples and deques alike.

A range with a step picks every so many elements of the slice, starting with its first. To get a slice backwards, reverse it:

```ndc
print("Hello world"[(0..11).step_by(2)]);     // Hlowrd
print([1, 2, 3, 4, 5, 6][(1..).step_by(2)]);  // [2,4,6]
print([1, 2, 3, 4, 5][0..-1].reversed());     // [4,3,2,1]
```
