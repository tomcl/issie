module Version
let VERSION = [ "6" ; "3" ; "21" ]

// The first 12  white-space separated words in this file must be in the above format - note that spaces are required.
// This works as valid F# data for displaying the code version and can also be read programmatically from the master branch github file

let VersionString = 
    if List.length VERSION < 3 then failwithf "Badly formatted version %A (VERSION must be list of 3 or more strings)" VERSION
    VERSION 
    |> List.map (fun (i:string)-> i.ToString()) |> String.concat "."
    |> fun s -> "v" + s

/// The numbers in a version written "6.3.19" or "v6.3.19". None if that is not what it is.
let tryParse (version: string) : int list option =
    let parts = version.Trim().TrimStart('v').Split('.') |> Array.toList
    let numbers =
        parts
        |> List.choose (fun part ->
            match System.Int32.TryParse part with
            | true, n when n >= 0 -> Some n
            | _ -> None)
    if numbers.Length = parts.Length then Some numbers else None

/// Whether `required` is a later version than `current`. Compared as numbers: as text, 6.10.0
/// would come before 6.9.0. Something that is not a version asks for nothing.
let isLaterThan (current: string) (required: string) =
    match tryParse required, tryParse current with
    | Some req, Some cur -> req > cur
    | _ -> false

/// Whether `required` is a later version than the Issie now running.
let isLaterThanThis (required: string) = isLaterThan VersionString required
