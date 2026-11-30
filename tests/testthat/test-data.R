test_that("S7_data supports class-vector-only objects", {
  foo := new_class(parent = class_list, package = NULL)
  x <- structure(list(x = 1L), class = class(foo()))
  expect_identical(S7_data(x), list(x = 1L))

  S7_data(x) <- list(y = 2L)
  expect_identical(S7_data(x), list(y = 2L))
  expect_identical(class(x), class(foo()))
})

test_that("S7_data retrieves .data", {
  text := new_class(class_character)
  x <- text("hi")
  expect_equal(S7_data(x), "hi")
})

test_that("S7_data strips properties", {
  text := new_class(class_character)
  text := new_class(
    class_character,
    properties = list(x = class_integer)
  )
  x <- text("hi", x = 10L)
  expect_equal(attributes(S7_data(x)), NULL)
})

test_that("S7_data preserves non-property attributes when retrieving .data", {
  text := new_class(class_character)
  val <- c(foo = "hi", bar = "ho")
  expect_equal(names(S7_data(text(val))), names(val))
})

test_that("S7_data preserves user S7_version attributes (#711)", {
  Text := new_class(parent = class_character)
  data <- structure("hi", S7_version = "user")
  x <- Text(.data = data)
  expect_identical(attr(x, "S7_version", exact = TRUE), "user")
  expect_identical(S7_data(x), data)

  replacement <- structure("bye", S7_version = "replacement")
  S7_data(x) <- replacement
  expect_identical(attr(x, "_S7_version", exact = TRUE), 1L)
  expect_identical(S7_data(x), replacement)
})

test_that("S7_data lets you set data", {
  text := new_class(class_character)
  x <- text("foo")
  S7_data(x) <- "bar"
  expect_equal(x, text("bar"))
})

test_that("S7_data preserves the object's representation version (#711)", {
  Text := new_class(parent = class_character)
  x <- Text(.data = "foo")
  S7_data(x) <- "bar"
  expect_identical(attr(x, "_S7_version", exact = TRUE), 1L)
  expect_identical(S7_data(x), "bar")

  attr(x, "_S7_version") <- NULL
  S7_data(x) <- Text(.data = "baz")
  expect_null(attr(x, "_S7_version", exact = TRUE))
  expect_identical(S7_data(x), "baz")
})

test_that("S7_data preserves names from the new data (#478)", {
  text := new_class(class_character)
  foo := new_class(class_list)
  x <- foo(list(a = 1, b = 2, c = 3))
  S7_data(x) <- list(b = 2, c = 3)
  expect_equal(x, foo(list(b = 2, c = 3)))

  x <- foo(list(a = 1, b = 2))
  S7_data(x) <- foo(list(a = 1, b = 2, c = 3))
  expect_equal(x, foo(list(a = 1, b = 2, c = 3)))
})

test_that("S7_data preserves S7 properties when setting data", {
  text := new_class(class_character)
  foo := new_class(
    class_list,
    properties = list(extra = class_character)
  )
  x <- foo(list(a = 1), extra = "hi")
  S7_data(x) <- list(z = 99)
  expect_equal(x@extra, "hi")
  expect_equal(names(x), "z")
})

test_that("S7_data returned by a getter can be passed to the constructor", {
  Number := new_class(
    parent = class_integer,
    properties = list(
      .getting_prop = new_property(getter = \(self) S7_data(self))
    )
  )
  x <- Number(.data = c(a = 1L))
  data <- x@.getting_prop
  expect_identical(data, c(a = 1L))
  expect_identical(Number(.data = data)@.getting_prop, c(a = 1L))
})

test_that("a getter can replace S7_data and run again on its result", {
  Box := new_class(
    parent = class_integer,
    properties = list(
      next_box = new_property(getter = function(self) {
        S7_data(self) <- S7_data(self)[[1L]] + 1L
        self
      })
    )
  )
  box <- Box(.data = 0L)
  expect_identical(S7_data(box@next_box@next_box), 2L)

  attr(box, "_S7_version") <- NULL
  next_box <- box@next_box
  expect_identical(S7_data(next_box@next_box), 2L)
  expect_null(attr(next_box, "_S7_version", exact = TRUE))
})

test_that("a getter can run again on a copy returned inside a list", {
  Box := new_class(
    parent = class_integer,
    properties = list(
      children = new_property(getter = function(self) {
        S7_data(self) <- S7_data(self)[[1L]] + 1L
        list(self, unserialize(serialize(self, NULL)))
      })
    )
  )
  children <- Box(.data = 0L)@children
  for (child in children) {
    expect_identical(S7_data(child@children[[1L]]), 2L)
  }
})

test_that("replacing S7_data keeps validation deferred", {
  Positive := new_class(
    parent = class_double,
    validator = \(self) if (any(self < 0)) "must be positive"
  )
  x <- valid_eventually(Positive(.data = 1), function(self) {
    S7_data(self) <- -1
    expect_identical(S7_data(self), -1)
    S7_data(self) <- 2
    self
  })
  expect_identical(S7_data(x), 2)
})

test_that("replacing S7_data in a setter validates only once", {
  validations <- 0L
  Number := new_class(
    parent = class_double,
    properties = list(
      value = new_property(setter = function(self, value) {
        S7_data(self, check = FALSE) <- value
        self@mirror <- value
        self
      }),
      mirror = class_double
    ),
    validator = function(self) {
      validations <<- validations + 1L
      NULL
    }
  )
  x <- Number(.data = 1, value = 2)
  expect_identical(validations, 1L)
  expect_identical(S7_data(x), x@mirror)
})

test_that("a copy saved inside a setter runs its setter and validator", {
  checked <- integer()
  saved <- NULL
  Box := new_class(
    parent = class_integer,
    properties = list(
      value = new_property(setter = function(self, value) {
        S7_data(self, check = FALSE) <- value
        saved <<- self
        self@value <- 2L * value
        self
      })
    ),
    validator = function(self) {
      checked <<- c(checked, self@value)
      NULL
    }
  )
  box <- Box(.data = 0L, value = 1L)
  expect_identical(box@value, 2L)
  saved@value <- 3L
  expect_identical(saved@value, 6L)
  expect_identical(checked, c(2L, 6L))
})

test_that("S7_data preserves S3 class from parent (#380)", {
  text := new_class(class_character)
  mydf := new_class(class_data.frame)
  df <- data.frame(x = 1, y = 2)
  expect_equal(S7_data(mydf(df)), df)
})

test_that("S7_data preserves S3 class from grandparent", {
  text := new_class(class_character)
  mydf := new_class(class_data.frame)
  mydf2 := new_class(mydf)
  df <- data.frame(x = 1, y = 2)
  expect_equal(S7_data(mydf2(df)), df)
})

test_that("S7_data preserves S3 class from an external parent", {
  dep := local_package({
    MyDF := new_class(parent = class_data.frame)
  })
  MyDF := new_external_class(package = "dep")
  Sub := new_class(parent = MyDF)

  df <- data.frame(x = 1, y = 2)
  expect_equal(S7_data(Sub(df)), df)
})

test_that("S7_data does not add class when parent is a base type", {
  text := new_class(class_character)
  mychar := new_class(class_character)
  expect_null(attr(S7_data(mychar("x")), "class", exact = TRUE))
})
