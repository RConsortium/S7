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
#> 1 foo_S7(x)    6.44µs   7.16µs   132198.    10.9KB     26.4
#> 2 foo_S3(x)    2.62µs   2.88µs   312864.        0B     31.3
#> 3 foo_S4(x)    2.77µs   3.08µs   313438.        0B     31.3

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
#> 1 bar_S7(x, y)  13.64µs  14.79µs    64809.        0B     25.9
#> 2 bar_S4(x, y)   7.42µs   8.09µs   120561.        0B     24.1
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
#>  1 best                 3          15   6.34µs   7.09µs   137154.        0B    27.4 
#>  2 worst                3          15    6.6µs   7.33µs   130946.        0B    26.2 
#>  3 best                 5          15   6.47µs   7.17µs   134780.        0B    27.0 
#>  4 worst                5          15   6.77µs   7.39µs   131600.        0B    26.3 
#>  5 best                10          15   6.39µs   7.05µs   137517.        0B    27.5 
#>  6 worst               10          15   6.92µs   7.48µs   129218.        0B    25.8 
#>  7 best                50          15   6.77µs    7.5µs   128844.        0B    25.8 
#>  8 worst               50          15   8.88µs    9.6µs   101590.        0B    20.3 
#>  9 best               100          15   7.06µs   7.71µs   126032.        0B    25.2 
#> 10 worst              100          15  11.29µs  11.98µs    81125.        0B    16.2 
#> 11 best                 3         100   6.63µs    7.3µs   132409.        0B    26.5 
#> 12 worst                3         100   6.93µs   7.63µs   126402.        0B    25.3 
#> 13 best                 5         100    6.6µs   7.27µs   132322.        0B    26.5 
#> 14 worst                5         100   7.08µs   7.64µs   126696.        0B    25.3 
#> 15 best                10         100   6.67µs   7.24µs   133695.        0B    26.7 
#> 16 worst               10         100   7.46µs   8.03µs   120358.        0B    24.1 
#> 17 best                50         100   6.77µs   7.42µs   130469.        0B    26.1 
#> 18 worst               50         100  13.03µs  13.78µs    70854.        0B    14.2 
#> 19 best               100         100   7.04µs    7.7µs   124526.        0B    24.9 
#> 20 worst              100         100  20.42µs  21.32µs    45104.        0B     9.02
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
#>  1 best                 3          15   9.09µs  10.02µs    95430.        0B    28.6 
#>  2 worst                3          15   9.33µs  10.19µs    94440.        0B    28.3 
#>  3 best                 5          15   9.06µs   9.95µs    97404.        0B    29.2 
#>  4 worst                5          15   9.52µs  10.29µs    94133.        0B    28.2 
#>  5 best                10          15   9.11µs   9.94µs    97030.        0B    29.1 
#>  6 worst               10          15  10.02µs  10.81µs    86571.        0B    17.3 
#>  7 best                50          15   9.56µs   10.4µs    92834.        0B    27.9 
#>  8 worst               50          15  13.71µs  14.69µs    65705.        0B    19.7 
#>  9 best               100          15  10.14µs  11.05µs    87798.        0B    26.3 
#> 10 worst              100          15  18.61µs  19.52µs    49872.        0B    15.0 
#> 11 best                 3         100   9.31µs  10.25µs    92917.        0B    27.9 
#> 12 worst                3         100  10.18µs  11.13µs    84290.        0B    25.3 
#> 13 best                 5         100   9.11µs  10.03µs    96085.        0B    28.8 
#> 14 worst                5         100  10.21µs  10.96µs    88294.        0B    26.5 
#> 15 best                10         100   8.99µs   9.57µs   101471.        0B    30.5 
#> 16 worst               10         100  11.73µs  12.25µs    79686.        0B    23.9 
#> 17 best                50         100   9.71µs  10.28µs    94785.        0B    28.4 
#> 18 worst               50         100  21.32µs  21.87µs    44594.        0B    13.4 
#> 19 best               100         100  10.28µs  10.82µs    89955.        0B    27.0 
#> 20 worst              100         100     34µs   34.6µs    28311.        0B     8.50
```
