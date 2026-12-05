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
#> 1 foo_S7(x)    3.92µs   5.13µs   174637.    10.9KB     34.9
#> 2 foo_S3(x)    1.55µs   2.08µs   398288.        0B     39.8
#> 3 foo_S4(x)    1.67µs   2.35µs   389637.        0B     39.0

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
#> 1 bar_S7(x, y)   8.36µs  10.85µs    87828.        0B     35.1
#> 2 bar_S4(x, y)   4.62µs   6.17µs   150503.        0B     30.1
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
#>  1 best                 3          15   3.94µs    5.2µs   174566.        0B     34.9
#>  2 worst                3          15   4.09µs   5.37µs   170465.        0B     34.1
#>  3 best                 5          15   3.95µs   5.28µs   173283.        0B     34.7
#>  4 worst                5          15   4.19µs   5.51µs   167931.        0B     33.6
#>  5 best                10          15   3.95µs   5.31µs   172987.        0B     34.6
#>  6 worst               10          15    4.3µs   5.63µs   163631.        0B     32.7
#>  7 best                50          15   4.09µs    5.5µs   168077.        0B     33.6
#>  8 worst               50          15   5.65µs   7.09µs   132867.        0B     26.6
#>  9 best               100          15   4.32µs   5.69µs   162547.        0B     32.5
#> 10 worst              100          15   7.24µs   8.78µs   107768.        0B     21.6
#> 11 best                 3         100   4.08µs   5.41µs   169796.        0B     34.0
#> 12 worst                3         100   4.45µs   5.83µs   157126.        0B     31.4
#> 13 best                 5         100   4.09µs   5.45µs   166088.        0B     33.2
#> 14 worst                5         100    4.5µs    5.9µs   154748.        0B     31.0
#> 15 best                10         100      4µs   5.45µs   166140.        0B     33.2
#> 16 worst               10         100   4.84µs   6.18µs   148467.        0B     29.7
#> 17 best                50         100   4.09µs   5.47µs   166275.        0B     33.3
#> 18 worst               50         100    9.7µs  11.21µs    84846.        0B     17.0
#> 19 best               100         100   4.41µs   5.79µs   157862.        0B     31.6
#> 20 worst              100         100  16.91µs  18.72µs    51435.        0B     10.3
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
#>  1 best                 3          15    5.6µs   7.79µs   117693.        0B     35.3
#>  2 worst                3          15   5.96µs   8.13µs   113347.        0B     34.0
#>  3 best                 5          15   5.68µs   7.77µs   118681.        0B     35.6
#>  4 worst                5          15   6.09µs   8.25µs   112641.        0B     33.8
#>  5 best                10          15   5.62µs    7.9µs   116495.        0B     35.0
#>  6 worst               10          15   6.45µs   8.64µs   109061.        0B     21.8
#>  7 best                50          15   5.96µs   8.08µs   114155.        0B     34.3
#>  8 worst               50          15   8.76µs  10.96µs    84610.        0B     25.4
#>  9 best               100          15   6.29µs   8.43µs   110278.        0B     33.1
#> 10 worst              100          15  12.05µs   14.4µs    66068.        0B     19.8
#> 11 best                 3         100   5.99µs   8.22µs   112308.        0B     33.7
#> 12 worst                3         100   6.89µs   9.05µs   103103.        0B     30.9
#> 13 best                 5         100   5.72µs   7.89µs   116473.        0B     35.0
#> 14 worst                5         100   6.78µs   7.92µs   115467.        0B     34.7
#> 15 best                10         100   5.72µs    6.5µs   146456.        0B     44.0
#> 16 worst               10         100   8.13µs   8.93µs   107951.        0B     32.4
#> 17 best                50         100   6.21µs   7.11µs   133917.        0B     40.2
#> 18 worst               50         100  16.84µs   17.8µs    54793.        0B     16.4
#> 19 best               100         100   6.48µs   7.33µs   130400.        0B     39.1
#> 20 worst              100         100  27.95µs  28.86µs    33922.        0B     10.2
```
