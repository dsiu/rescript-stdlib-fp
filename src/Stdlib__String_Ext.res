// https://www.youtube.com/watch?v=h_D4P-KRNKs&list=PLguYJK7ydFE4aS8fq4D6DqjF6qsysxTnx&index=1

//
// [dsiu] my own utils
//
let words: string => array<string> = s =>
  switch String.trim(s) {
  | "" => []
  | trimmed => trimmed->String.splitByRegExp(/\s+/)->Array.keepSome
  }

let first: string => string = s => s->String.get(0)->Option.getOr("")

let last: string => string = s => s->String.get(String.length(s) - 1)->Option.getOr("")

let unlines: array<string> => string = lines =>
  switch lines {
  | [] => ""
  | _ => lines->Array.join("\n") ++ "\n"
  }
