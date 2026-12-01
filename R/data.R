#' Get/set underlying "base" data
#'
#' When an S7 class inherits from an existing base type, it can be useful
#' to work with the underlying object, i.e. the S7 object stripped of its
#' S7 class and properties. If the class inherits from an S3 class,
#' `S7_data()` preserves the S3 class so the result remains a valid
#' object of that type.
#'
#' Replacing the backing data can trigger validation inside [valid_eventually()].
#' If intermediate values would be invalid, edit a local copy of
#' `S7_data(object)` and assign the finished value back once. If a getter reads
#' its own property or a setter assigns to it, do that before replacing the
#' backing data. Accessing the property afterward can call the accessor again.
#'
#' @inheritParams prop
#' @param value Object used to replace the underlying data.
#' @return `S7_data()` returns the data stored in the base object;
#'   `S7_data<-()` is called for its side-effects and returns `object`
#'   invisibly.
#' @export
#' @examples
#' Text := new_class(parent = class_character)
#' y <- Text(c(foo = "bar"))
#' y
#' S7_data(y)
#'
#' S7_data(y) <- c("a", "b")
#' y
#'
#' # S3 classes are preserved
#' MyDF := new_class(parent = class_data.frame)
#' S7_data(MyDF(data.frame(x = 1, y = 2)))
S7_data <- function(object) {
  check_is_S7(object)
  check_not_environment(object, "S7_data()")

  out <- strip_s7_attrs(object, prop_storage_names(object))

  # Objects accepted by is_legacy_S7_object() have no parent metadata to restore.
  base <- base_parent(S7_class(object))
  if (is_S3_class(base)) {
    class(out) <- base$class
  }
  out
}

# Walk up the @parent chain to the first non-S7 ancestor (or S7_object),
# resolving external classes so the walk can continue through them.
base_parent <- function(class) {
  while (is_class(class)) {
    parent <- attr(class, "parent", exact = TRUE)
    if (is.null(parent)) {
      break
    }
    if (is_external_class(parent)) {
      parent <- resolve_external_class_req(
        parent,
        package = attr(class, "package", exact = TRUE)
      )
    }
    class <- parent
  }
  class
}

#' @export
#' @rdname S7_data
`S7_data<-` <- function(object, check = TRUE, value) {
  check_is_S7(object)
  check_not_environment(object, "S7_data<-")

  # Copying callback markers here would let an object saved inside
  # valid_eventually() keep skipping validation after the callback returns.
  s7_attrs <- c(prop_storage_names(object), S7_object_attrs)
  for (name in S7_callback_attrs) {
    attr(value, name) <- NULL
  }
  for (name in s7_attrs) {
    attr(value, name) <- attr(object, name, exact = TRUE)
  }
  if (isTRUE(check)) {
    validate(value)
  }
  return(invisible(value))
}

strip_s7_attrs <- function(object, prop_attrs) {
  # On a plain S3 object these names can be user attributes.
  callback_attrs <- if (has_S7_class(object)) {
    S7_callback_attrs
  }
  zap_attr(object, c(prop_attrs, S7_object_attrs, callback_attrs))
}

zap_attr <- function(x, names) {
  for (name in names) {
    attr(x, name) <- NULL
  }
  x
}
