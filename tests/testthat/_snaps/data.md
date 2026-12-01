# incoming backing data does not defer the destination's validation

    Code
      Positive(.data = self)
    Condition
      Error in `Positive()`:
      ! <Positive> object is invalid:
      - Values must be positive
    Code
      S7_data(x) <- self
    Condition
      Error in `validate()`:
      ! <Positive> object is invalid:
      - Values must be positive
