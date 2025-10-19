# Array Experiments

Learning how arrays work in Rust

- array
  - length must be known at compile time
  - type signature is composed of element type and length `[T; length]`
  - in this way they are similar to tuples in TS
  - cannot grow, unlike TS
- slice
  - similar to an array, but length is not know at build time
  - "a slice is a two-word object; the first word is a pointer to the data, the second word is the length of the slice"
    - Given only these two data, how does one know the size of each element in the slice?
      Does the 'data' know how big it is?
  - "Slices can be used to borrow a section of an array and have the type signature `&[T]`"
- tuple
  - tuples are fixed length and heterogenous, as expected
  - type signature `(T1, T2, ...)`
- Iterator
  - Iterator is trait, which is to say a group of abstract methods
  - What in TS would be called an interface
  - The Iterator trait contains only one method `next` which works how you would
    expect
- vector
  - can be grown
- Collections
  - "Most other data types represent one specific value, but collections can
    contain multiple values. Unlike the built-in array and tuple types, the data
    that these collections point to is stored on the heap, which means the amount
    of data does not need to be known at compile time and can grow or shrink as
    the program runs."
  - Exmaples include vector, string and hash map
- enumerate
  - Turns an interator of T in to an interator of (i, T) where i is the index
- collect
  - Turns an interator in to a collection
- iter
  - A function that creates an iterator

X

- & !
- mut
- let, let mut
  - "Variable bindings are immutable by default, but this can be overridden
    using the mut modifier"
  - Confusing coming from TS, where let means assignable and const means const

Not sure what a trait is, should look that up
Oh it's like haskell, where functions kind-of belong to
types, but there decalred seperately unlike typical OO languages
It's kindof polymorphism as a langauge feature, it's not a function with a
switch statement, and it's not a type def with loads of methods.
This is actually my preferred way to organise code.
