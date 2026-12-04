# Performance

``` r

library(S7)
```

The dispatch performance should be roughly on par with S3 and S4, though
as this is implemented in a package there is some overhead due to
`.Call` vs `.Primitive`.

``` r

Text := new_class(parent = class_character)
Number := new_class(parent = class_double)

x <- Text("hi")
y <- Number(1)

foo_S7 := new_generic("x")
method(foo_S7, Text) <- function(x, ...) paste0(x, "-foo")

foo_S3 <- function(x, ...) {
  UseMethod("foo_S3")
}

foo_S3.Text <- function(x, ...) {
  paste0(x, "-foo")
}

library(methods)
setOldClass(c("Number", "numeric", "S7_object"))
setOldClass(c("Text", "character", "S7_object"))

setGeneric("foo_S4", function(x, ...) standardGeneric("foo_S4"))
#> [1] "foo_S4"
setMethod("foo_S4", c("Text"), function(x, ...) paste0(x, "-foo"))

# Measure performance of single dispatch
bench::mark(foo_S7(x), foo_S3(x), foo_S4(x))
#> # A tibble: 3 × 6
#>   expression      min   median `itr/sec` mem_alloc `gc/sec`
#>   <bch:expr> <bch:tm> <bch:tm>     <dbl> <bch:byt>    <dbl>
#> 1 foo_S7(x)    4.86µs   5.83µs   162445.    10.9KB     32.5
#> 2 foo_S3(x)    1.99µs   2.41µs   372506.        0B     37.3
#> 3 foo_S4(x)    2.09µs   2.57µs   372627.        0B     37.3

bar_S7 := new_generic(c("x", "y"))
method(bar_S7, list(Text, Number)) <- function(x, y, ...) paste0(x, "-", y, "-bar")

setGeneric("bar_S4", function(x, y, ...) standardGeneric("bar_S4"))
#> [1] "bar_S4"
setMethod("bar_S4", c("Text", "Number"), function(x, y, ...) paste0(x, "-", y, "-bar"))

# Measure performance of double dispatch
bench::mark(bar_S7(x, y), bar_S4(x, y))
#> # A tibble: 2 × 6
#>   expression        min   median `itr/sec` mem_alloc `gc/sec`
#>   <bch:expr>   <bch:tm> <bch:tm>     <dbl> <bch:byt>    <dbl>
#> 1 bar_S7(x, y)   9.82µs  11.29µs    85878.        0B     34.4
#> 2 bar_S4(x, y)   5.55µs   6.51µs   149358.        0B     29.9
```

A potential optimization is caching based on the class names, but lookup
should be fast without this.

The following benchmark generates a class hierarchy of different levels
and lengths of class names and compares the time to dispatch on the
first class in the hierarchy vs the time to dispatch on the last class.

We find that even in very extreme cases (e.g. 100 deep hierarchy 100 of
character class names) the overhead is reasonable, and for more
reasonable cases (e.g. 10 deep hierarchy of 15 character class names)
the overhead is basically negligible.

``` r

library(S7)

gen_character <- function (n, min = 5, max = 25, values = c(letters, LETTERS, 0:9)) {
  lengths <- sample(min:max, replace = TRUE, size = n)
  values <- sample(values, sum(lengths), replace = TRUE)
  starts <- c(1, cumsum(lengths)[-n] + 1)
  ends <- cumsum(lengths)
  mapply(function(start, end) paste0(values[start:end], collapse=""), starts, ends)
}

bench::press(
  num_classes = c(3, 5, 10, 50, 100),
  class_nchar = c(15, 100),
  {
    # Construct a class hierarchy with that number of classes
    Text := new_class(parent = class_character)
    parent <- Text
    classes <- gen_character(num_classes, min = class_nchar, max = class_nchar)
    env <- new.env()
    for (x in classes) {
      assign(x, new_class(x, parent = parent), env)
      parent <- get(x, env)
    }

    # Get the last defined class
    cls <- parent

    # Construct an object of that class
    x <- do.call(cls, list("hi"))

    # Define a generic and a method for the last class (best case scenario)
    foo_S7 := new_generic("x")
    method(foo_S7, cls) <- function(x, ...) paste0(x, "-foo")

    # Define a generic and a method for the first class (worst case scenario)
    foo2_S7 := new_generic("x")
    method(foo2_S7, S7_object) <- function(x, ...) paste0(x, "-foo")

    bench::mark(
      best = foo_S7(x),
      worst = foo2_S7(x)
    )
  }
)
#> # A tibble: 20 × 8
#>    expression num_classes class_nchar      min   median `itr/sec` mem_alloc `gc/sec`
#>    <bch:expr>       <dbl>       <dbl> <bch:tm> <bch:tm>     <dbl> <bch:byt>    <dbl>
#>  1 best                 3          15   4.79µs   5.77µs   167678.        0B     33.5
#>  2 worst                3          15   4.89µs    5.9µs   163497.        0B     32.7
#>  3 best                 5          15   4.82µs   5.72µs   169143.        0B     33.8
#>  4 worst                5          15   5.05µs   5.91µs   163614.        0B     32.7
#>  5 best                10          15   4.86µs   5.84µs   165477.        0B     33.1
#>  6 worst               10          15   5.18µs   6.13µs   157594.        0B     31.5
#>  7 best                50          15   5.05µs   5.97µs   161471.        0B     32.3
#>  8 worst               50          15   6.53µs   7.46µs   130432.        0B     26.1
#>  9 best               100          15   5.33µs    6.2µs   156142.        0B     31.2
#> 10 worst              100          15   8.21µs   9.16µs   106523.        0B     21.3
#> 11 best                 3         100   4.89µs   5.91µs   163318.        0B     32.7
#> 12 worst                3         100   5.23µs   6.13µs   156002.        0B     31.2
#> 13 best                 5         100   4.89µs    5.8µs   164611.        0B     32.9
#> 14 worst                5         100   5.26µs   6.11µs   157094.        0B     31.4
#> 15 best                10         100   4.93µs   5.78µs   166140.        0B     33.2
#> 16 worst               10         100   5.62µs   6.42µs   149806.        0B     30.0
#> 17 best                50         100   5.06µs   6.04µs   158189.        0B     31.6
#> 18 worst               50         100  10.01µs  10.98µs    88185.        0B     17.6
#> 19 best               100         100    5.4µs   6.37µs   150437.        0B     30.1
#> 20 worst              100         100  15.85µs  16.91µs    57867.        0B     11.6
```

And the same benchmark using double-dispatch

``` r

bench::press(
  num_classes = c(3, 5, 10, 50, 100),
  class_nchar = c(15, 100),
  {
    # Construct a class hierarchy with that number of classes
    Text := new_class(parent = class_character)
    parent <- Text
    classes <- gen_character(num_classes, min = class_nchar, max = class_nchar)
    env <- new.env()
    for (x in classes) {
      assign(x, new_class(x, parent = parent), env)
      parent <- get(x, env)
    }

    # Get the last defined class
    cls <- parent

    # Construct an object of that class
    x <- do.call(cls, list("hi"))
    y <- do.call(cls, list("ho"))

    # Define a generic and a method for the last class (best case scenario)
    foo_S7 := new_generic(c("x", "y"))
    method(foo_S7, list(cls, cls)) <- function(x, y, ...) paste0(x, y, "-foo")

    # Define a generic and a method for the first class (worst case scenario)
    foo2_S7 := new_generic(c("x", "y"))
    method(foo2_S7, list(S7_object, S7_object)) <- function(x, y, ...) paste0(x, y, "-foo")

    bench::mark(
      best = foo_S7(x, y),
      worst = foo2_S7(x, y)
    )
  }
)
#> # A tibble: 20 × 8
#>    expression num_classes class_nchar      min   median `itr/sec` mem_alloc `gc/sec`
#>    <bch:expr>       <dbl>       <dbl> <bch:tm> <bch:tm>     <dbl> <bch:byt>    <dbl>
#>  1 best                 3          15   6.83µs   8.09µs   116859.        0B     35.1
#>  2 worst                3          15   6.97µs   8.29µs   114766.        0B     34.4
#>  3 best                 5          15   6.79µs   7.96µs   119446.        0B     35.8
#>  4 worst                5          15   7.23µs   8.33µs   114653.        0B     34.4
#>  5 best                10          15    6.8µs   8.08µs   117533.        0B     35.3
#>  6 worst               10          15   7.45µs    8.6µs   111865.        0B     22.4
#>  7 best                50          15    7.2µs   8.62µs   109774.        0B     32.9
#>  8 worst               50          15  10.24µs  11.52µs    83579.        0B     25.1
#>  9 best               100          15   7.68µs    8.9µs   107111.        0B     32.1
#> 10 worst              100          15  13.86µs  15.11µs    63925.        0B     19.2
#> 11 best                 3         100   7.08µs    8.3µs   114411.        0B     34.3
#> 12 worst                3         100   7.75µs   9.13µs   104033.        0B     31.2
#> 13 best                 5         100   6.78µs   8.08µs   117696.        0B     35.3
#> 14 worst                5         100   7.71µs   8.62µs   111272.        0B     33.4
#> 15 best                10         100   6.77µs   7.45µs   129113.        0B     38.7
#> 16 worst               10         100   8.92µs   9.57µs   102129.        0B     30.6
#> 17 best                50         100   7.45µs   8.05µs   121389.        0B     36.4
#> 18 worst               50         100  16.59µs  17.27µs    56869.        0B     17.1
#> 19 best               100         100    7.6µs   8.34µs   116602.        0B     35.0
#> 20 worst              100         100  26.48µs   27.2µs    36202.        0B     10.9
```
