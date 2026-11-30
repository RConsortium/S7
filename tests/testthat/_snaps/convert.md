# can register convert methods

    Code
      convert(obj, to = class_double)
    Condition
      Error in `as.double()`:
      ! cannot coerce type 'object' to vector of type 'double'

# downcasts only splice plain lists of property values

    Code
      convert(1L, Box, df)
    Condition
      Error in `convert()`:
      ! All arguments to `...` must be named.

# downcasting an S3 marker reports an ambiguous .data override

    Code
      convert(x, to = Child, .data = 1L)
    Condition
      Error in `convert()`:
      ! Can't override the `.data` property in a default downcast.
      The constructor receives the source object as `.data`.
      Define a `convert()` method to pass both values.

# fallback convert rejects sibling S7 objects with additional S3 classes

    Code
      convert(child, to = Sibling)
    Condition
      Error in `convert()`:
      ! Can't find method with dispatch classes:
      - from: <Child>
      - to  : <Sibling>

# convert() errors when upcasting to an abstract class (#680)

    Code
      convert(Bar(), Foo)
    Condition
      Error in `convert()`:
      ! Can't convert to abstract class <Foo>.

# convert() errors when upcasting to an abstract S3 class (#686)

    Code
      convert(.POSIXct(1), class_POSIXt)
    Condition
      Error in `convert()`:
      ! Can't convert to abstract class <POSIXt>.

