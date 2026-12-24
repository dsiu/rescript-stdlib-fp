/**
  `fromMaybe(opt, default)` returns the value inside `Some(x)`, or `default` if `None`.

  @param {option<'a>} opt - The option to unwrap.
  @param {'a} default - The fallback value when `opt` is `None`.
  @return {'a} - The unwrapped value or `default`.
*/
let fromMaybe: (option<'a>, 'a) => 'a

/**
  `arrayToMaybe(xs)` returns the first element of an array as an option.

  @param {array<'a>} xs - The array to inspect.
  @return {option<'a>} - `Some` with the first element, or `None` if the array is empty.
*/
let arrayToMaybe: array<'a> => option<'a>

/**
  `listToMaybe(xs)` returns the first element of a list as an option.

  @param {list<'a>} xs - The list to inspect.
  @return {option<'a>} - `Some` with the first element, or `None` if the list is empty.
*/
let listToMaybe: list<'a> => option<'a>
