test_that("validate() validates object and type recursively", {
  klass := new_class(
    package = NULL,
    properties = list(x = class_double, y = class_double),
    validator = function(self) {
      c(
        if (self@x < 0) "x must be positive",
        if (self@y > 0) "y must be negative"
      )
    }
  )

  expect_snapshot(error = TRUE, {
    obj <- klass(1, -1)
    attr(obj, "x") <- -1
    validate(obj)

    attr(obj, "x") <- "y"
    validate(obj)
  })

  klass2 := new_class(
    parent = klass,
    package = NULL,
    properties = list(z = class_double)
  )
  expect_snapshot(error = TRUE, {
    obj <- klass2(1, -1, 1)
    attr(obj, "x") <- -1
    validate(obj)

    attr(obj, "x") <- "y"
    attr(obj, "z") <- "y"
    validate(obj)
  })
})

test_that("validate() accepts objects that carry no class metadata", {
  Foo := new_class(package = NULL)

  expect_equal(validate(S7_object()), S7_object())
  expect_equal(validate(Foo), Foo)
})

test_that("validate checks base type", {
  Double := new_class(package = NULL, parent = class_double)
  x <- Double(10)
  mode(x) <- "character"

  expect_snapshot(error = TRUE, validate(x))
})

test_that("validate runs property validators for base type properties", {
  Positive := new_class(
    package = NULL,
    properties = list(
      x = new_property(
        class_double,
        validator = function(value) if (value < 0) "must be positive"
      )
    )
  )
  expect_snapshot(error = TRUE, Positive(x = -1))
})

test_that("validate runs class validators for non-base type properties", {
  Wrapper := new_class(package = NULL, properties = list(x = class_factor))
  obj <- Wrapper(x = factor("a"))
  attr(obj, "x") <- structure(1L, class = "factor")

  expect_snapshot(error = TRUE, validate(obj))
})

test_that("validate checks the type of setters", {
  foo := new_class(
    package = NULL,
    properties = list(
      x = new_property(
        class_double,
        setter = function(self, value) {
          self@x <- as.character(value)
          self
        }
      )
    )
  )
  expect_snapshot(foo(x = 123), error = TRUE)
})

test_that("validate does not check type of getters", {
  # because getters can be peform arbitrary computation and we want
  # validation to always be cheap

  prop <- new_property(class_integer, getter = function(self) "x")
  foo := new_class(properties = list(x = prop))

  expect_no_error(foo())
})

test_that("valid eventually calls the validation function only at the end", {
  foo := new_class(
    properties = list(x = class_double),
    validator = function(self) if (self@x < 0) "must be positive"
  )
  obj <- foo(10)

  obj <- valid_eventually(obj, function(self) {
    self@x <- -1
    self@x <- 1
    self
  })
  expect_error(validate(obj), NA)
})

test_that("valid implicitly does _not_ call the validation function", {
  foo := new_class(
    properties = list(x = class_double),
    validator = function(self) if (self@x < 0) "must be positive"
  )
  obj <- foo(10)

  obj <- valid_implicitly(obj, function(self) {
    self@x <- -1
    self
  })
  expect_error(validate(obj), "must be positive")
})

test_that("valid_eventually() resumes validation on retained copies", {
  Positive := new_class(
    parent = class_integer,
    package = NULL,
    properties = list(previous = class_any),
    validator = \(self) if (any(self < 0L)) "must be positive"
  )
  box <- valid_eventually(Positive(.data = 1L), function(self) {
    S7_data(self) <- 2L
    self@previous <- self
    self
  })
  previous <- box@previous
  expect_snapshot(error = TRUE, S7_data(previous) <- -1L)
  S7_data(previous, check = FALSE) <- -1L
  expect_snapshot(error = TRUE, validate(previous))
})

test_that("unwinding nested validation leaves only the outer scope active", {
  retained <- NULL
  checked <- integer()
  Box := new_class(
    properties = list(x = class_integer),
    validator = function(self) {
      checked <<- c(checked, self@x)
      NULL
    }
  )
  valid_eventually(Box(x = 1L), function(self) {
    tryCatch(
      valid_implicitly(self, function(inner) {
        inner@x <- 2L
        retained <<- inner
        stop("leave callback")
      }),
      error = function(err) {
        expect_identical(conditionMessage(err), "leave callback")
      }
    )
    validate(retained)
    self
  })
  expect_identical(checked, c(1L, 1L))
  validate(retained)
  expect_identical(checked, c(1L, 1L, 2L))
})

test_that("a .should_validate property is independent of deferred validation", {
  checked <- integer()
  Box := new_class(
    properties = list(.should_validate = class_integer),
    validator = function(self) {
      checked <<- c(checked, self@.should_validate)
      NULL
    }
  )
  box <- Box(.should_validate = 1L)
  box <- valid_eventually(box, function(self) {
    self@.should_validate <- 2L
    valid_implicitly(self, function(self) {
      self@.should_validate <- 3L
      self
    })
  })

  expect_identical(checked, c(1L, 3L))
  expect_identical(box@.should_validate, 3L)
})

test_that("deferred validation preserves S4 slots", {
  local_S4_classes()
  checked <- integer()
  ValidatedBox := new_class(
    properties = list(x = class_integer),
    validator = function(self) {
      checked <<- c(checked, self@x)
      NULL
    }
  )
  S4_register(ValidatedBox)
  methods::setClass(
    "ValidationSlot",
    contains = S4_contains(ValidatedBox),
    slots = c(`_should_validate` = "integer")
  )
  box <- methods::new("ValidationSlot", x = 1L, `_should_validate` = 10L)

  checked <- integer()
  prop(box, "x") <- 2L
  box <- valid_eventually(box, function(self) {
    expect_identical(methods::slot(self, "_should_validate"), 10L)
    methods::slot(self, "_should_validate") <- 20L
    prop(self, "x") <- 3L
    self
  })
  expect_identical(checked, c(2L, 3L))
  expect_identical(methods::slot(box, "_should_validate"), 20L)
})


test_that("property validation errors have class S7_error_validation_failed", {
  klass := new_class(
    package = NULL,
    properties = list(x = class_double),
    validator = function(self) if (self@x < 0) "x must be positive"
  )
  obj <- klass(1)
  attr(obj, "x") <- "bad"
  expect_error(validate(obj), class = "S7_error_validation_failed")
})

test_that("class validator errors have class S7_error_validation_failed", {
  klass := new_class(
    package = NULL,
    properties = list(x = class_double),
    validator = function(self) if (self@x < 0) "x must be positive"
  )
  obj <- klass(1)
  attr(obj, "x") <- -1
  expect_error(validate(obj), class = "S7_error_validation_failed")
})

test_that("inherited property validators run only once during construction", {
  x_calls <- 0L
  parent := new_class(
    package = NULL,
    properties = list(
      x = new_property(
        validator = function(value) {
          x_calls <<- x_calls + 1L
          NULL
        },
        default = 1
      )
    )
  )
  child := new_class(package = NULL, parent = parent)
  grandchild := new_class(package = NULL, parent = child)

  x_calls <- 0L
  parent()
  expect_equal(x_calls, 1L)

  x_calls <- 0L
  child()
  expect_equal(x_calls, 1L)

  x_calls <- 0L
  grandchild()
  expect_equal(x_calls, 1L)
})

test_that("overridden property validators run during construction", {
  parent_calls <- 0L
  child_calls <- 0L
  parent := new_class(
    package = NULL,
    properties = list(
      x = new_property(
        validator = function(value) {
          parent_calls <<- parent_calls + 1L
          NULL
        },
        default = 1
      )
    )
  )
  child := new_class(
    package = NULL,
    parent = parent,
    properties = list(
      x = new_property(
        validator = function(value) {
          child_calls <<- child_calls + 1L
          NULL
        },
        default = 1
      )
    )
  )

  parent_calls <- 0L
  child_calls <- 0L
  child()
  expect_equal(parent_calls, 1L)
  expect_equal(child_calls, 1L)
})


test_that("factors with missing values do not cause an error inside validate_factor", {
  factor_completely_empty <- factor(NA)
  factor_mixed <- factor(c("something", NA))

  expect_null(validate_factor(factor_completely_empty))
  expect_null(validate_factor(factor_mixed))

  TestObj := new_class(properties = list(val = class_factor))
  expect_no_error(TestObj(val = factor_completely_empty))
  expect_no_error(TestObj(val = factor_mixed))
})
