/**
  `words(s)` splits a string into an array of non-empty words separated by whitespace.

  @param {string} s - The string to split.
  @return {array<string>} - An array of words, or `[]` if the string is empty or contains only whitespace.
*/
let words: string => array<string>

/**
  `first(s)` retrieves the first character of a string, or `""` if the string is empty.

  @param {string} s - The string from which to retrieve the first character.
  @return {string} - The first character of the string, or `""` for an empty string.
*/
let first: string => string

/**
  `last(s)` retrieves the last character of a string, or `""` if the string is empty.

  @param {string} s - The string from which to retrieve the last character.
  @return {string} - The last character of the string, or `""` for an empty string.
*/
let last: string => string

/**
  `unlines(lines)` joins an array of strings, appending a newline character to each line.

  @param {array<string>} lines - The array of lines to join.
  @return {string} - The joined string with trailing newlines, or `""` for an empty array.
*/
let unlines: array<string> => string
