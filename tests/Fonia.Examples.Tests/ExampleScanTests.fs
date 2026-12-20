module Fonia.Examples.Tests.ExampleScanTests

open Xunit
open Fonia.Examples.Tests.ExampleScan
open Fonia.Examples.Tests.Support

/// <summary>
/// The line a finding points at.
/// </summary>
/// <param name="found">The finding.</param>
/// <returns>The line, counted from 1.</returns>
let private lineOf found =
    match found with
    | UnusedBinding(line, _)
    | LineTooLong(line, _) -> line
    | TabCharacter line
    | BodyNotFourSpacesIn line
    | PaddedSpaces line
    | TrailingPipe line -> line

/// <summary>
/// What the scan must find in each bad fixture, written by hand from the fixture's lines.
/// </summary>
/// <returns>Each fixture's name with its findings.</returns>
let private expectedForBad () =
    [ "unused-function", [ UnusedBinding(1, "brightness") ]
      "unused-value", [ UnusedBinding(1, "tempo") ]
      "unused-recursive-only", [ UnusedBinding(1, "spin") ]
      "unused-qualified-lookalike", [ UnusedBinding(1, "pitch") ]
      "unused-whole-word", [ UnusedBinding(1, "note") ]
      "unused-in-string-only", [ UnusedBinding(1, "label") ]
      "unused-active-pattern", [ UnusedBinding(1, "Loud") ]
      "unused-tuple-half", [ UnusedBinding(1, "high") ]
      "unused-modifiers", [ UnusedBinding(1, "twice") ]
      "tab-character", [ TabCharacter 2 ]
      "body-two-spaces", [ BodyNotFourSpacesIn 2 ]
      "body-eight-spaces", [ BodyNotFourSpacesIn 2 ]
      "body-not-indented", [ BodyNotFourSpacesIn 2 ]
      "body-nested", [ BodyNotFourSpacesIn 3 ]
      "padded-equals", [ PaddedSpaces 2 ]
      "padded-pipes", [ PaddedSpaces 2 ]
      "line-too-long", [ LineTooLong(1, 121) ]
      "trailing-pipe", [ TrailingPipe 2 ]
      "trailing-backward-pipe", [ TrailingPipe 2 ]
      "several-faults", [ UnusedBinding(1, "brightness"); BodyNotFourSpacesIn 2; PaddedSpaces 4; TrailingPipe 4 ] ]

/// <summary>
/// The text of a fixture.
/// </summary>
/// <param name="kind">The folder: good, bad or misses.</param>
/// <param name="name">The fixture's name.</param>
/// <returns>The text.</returns>
let private fixtureText kind name =
    fixtures kind |> List.find (fst >> (=) name) |> snd

/// <summary>
/// The longest line an example may have is a hundred and twenty characters.
/// </summary>
[<Fact>]
let ``the longest line an example may have is a hundred and twenty characters`` () = same 120 maximumLineLength

/// <summary>
/// Every good fixture passes, and there are enough of them to mean something.
/// </summary>
[<Fact>]
let ``every good fixture passes, and there are enough of them to mean something`` () =
    let all = fixtures "good"

    if List.length all < 11 then
        Assert.Fail $"only {List.length all} good fixtures"

    for name, text in all do
        same (name, []) (name, findings Set.empty text)

/// <summary>
/// Every bad fixture gives exactly the findings written for it, and none is missing from the table.
/// </summary>
[<Fact>]
let ``every bad fixture gives exactly the findings written for it, and none is missing from the table`` () =
    let expected = expectedForBad ()
    same (fixtures "bad" |> List.map fst |> List.sort) (expected |> List.map fst |> List.sort)

    for name, wanted in expected do
        same (name, List.sort wanted) (name, findings Set.empty (fixtureText "bad" name) |> List.sort)

/// <summary>
/// A function defined and never called is refused.
/// </summary>
[<Fact>]
let ``a function defined and never called is refused`` () =
    same [ UnusedBinding(1, "brightness") ] (findings Set.empty (fixtureText "bad" "unused-function"))

/// <summary>
/// Findings come in the order of their lines.
/// </summary>
[<Fact>]
let ``findings come in the order of their lines`` () =
    let lines = findings Set.empty (fixtureText "bad" "several-faults") |> List.map lineOf
    same (List.sort lines) lines

/// <summary>
/// A name in the allowed set is not reported, and only that name.
/// </summary>
[<Fact>]
let ``a name in the allowed set is not reported, and only that name`` () =
    same [] (findings (Set [ "brightness" ]) (fixtureText "bad" "unused-function"))
    same [ UnusedBinding(1, "high") ] (findings (Set [ "low" ]) (fixtureText "bad" "unused-tuple-half"))

/// <summary>
/// An allowed name does not hide a fault of layout.
/// </summary>
[<Fact>]
let ``an allowed name does not hide a fault of layout`` () =
    same
        [ BodyNotFourSpacesIn 2; PaddedSpaces 4; TrailingPipe 4 ]
        (findings (Set [ "brightness" ]) (fixtureText "bad" "several-faults") |> List.sort)

/// <summary>
/// The layout scan does not report an unused binding and the unused scan does not report layout.
/// </summary>
[<Fact>]
let ``the layout scan does not report an unused binding and the unused scan does not report layout`` () =
    let text = fixtureText "bad" "several-faults"
    same [ BodyNotFourSpacesIn 2; PaddedSpaces 4; TrailingPipe 4 ] (layout text |> List.sort)
    same [ UnusedBinding(1, "brightness") ] (unused text)

/// <summary>
/// The known blind spots are pinned, each accepted today and so a decision to change on purpose.
/// </summary>
[<Fact>]
let ``the known blind spots are pinned, each accepted today and so a decision to change on purpose`` () =
    let names = fixtures "misses" |> List.map fst
    same [ "nested-unused"; "shadowed-parameter"; "shadowed-redefinition"; "trailing-spaces" ] names

    for name, text in fixtures "misses" do
        same (name, []) (name, findings Set.empty text)

/// <summary>
/// The last binding of a file may stay unused even when it is the only binding.
/// </summary>
[<Fact>]
let ``the last binding of a file may stay unused even when it is the only binding`` () =
    same [] (findings Set.empty "let song = Synth.saw Port.pitch\n")

/// <summary>
/// An empty text, and a text of blank lines, have no findings.
/// </summary>
[<Fact>]
let ``an empty text, and a text of blank lines, have no findings`` () =
    same [] (findings Set.empty "")
    same [] (findings Set.empty "\n\n")

/// <summary>
/// A text with Windows line ends gives the same findings and the same line numbers as one with line feeds.
/// </summary>
[<Fact>]
let ``a text with Windows line ends gives the same findings and the same line numbers as one with line feeds`` () =
    let text = "let a = 1\n\nlet b = a\n  \nlet c =\n  b\n"
    let windows = text.Replace("\n", "\r\n")
    same (findings Set.empty text) (findings Set.empty windows)
    same [ BodyNotFourSpacesIn 6 ] (findings Set.empty windows)

/// <summary>
/// A line of exactly the maximum passes and one more character is refused.
/// </summary>
[<Fact>]
let ``a line of exactly the maximum passes and one more character is refused`` () =
    let line length = "printfn \"" + String.replicate (length - 10) "a" + "\""
    same [] (findings Set.empty (line 120))
    same [ LineTooLong(1, 121) ] (findings Set.empty (line 121))

/// <summary>
/// A binding that ends a line with a comparison is not a body start.
/// </summary>
[<Fact>]
let ``a binding that ends a line with a comparison is not a body start`` () =
    same [] (findings Set.empty "let large = 3.0 >=\n                1.0\n")

/// <summary>
/// A run of spaces inside a string is not padding and a run outside it is.
/// </summary>
[<Fact>]
let ``a run of spaces inside a string is not padding and a run outside it is`` () =
    same [] (findings Set.empty "printfn \"a  b\"\n")
    same [ PaddedSpaces 1 ] (findings Set.empty "printfn  \"a  b\"\n")

/// <summary>
/// Fences give the kind, the first line and the heading of each F# block and skip the others.
/// </summary>
[<Fact>]
let ``fences give the kind, the first line and the heading of each F# block and skip the others`` () =
    let markdown =
        String.concat
            "\n"
            [ "# Title"
              "### 1. A rule"
              "```fsharp real"
              "let a = 1"
              "```"
              "```text"
              "not code"
              "```"
              "```fsharp surface"
              "x |> f"
              "y |> g"
              "```"
              "### 2. Another"
              "```fsharp rejected"
              "bad"
              "```"
              "```fsharp rejected caught"
              "worse"
              "```"
              "```fsharp"
              "bare"
              "```"
              "```fsharp good"
              "guess"
              "```" ]

    let found = fences markdown |> List.map (fun fence -> fence.Kind, fence.StartLine, fence.Heading, fence.Text)

    same
        [ Real, 4, "### 1. A rule", "let a = 1"
          Surface, 10, "### 1. A rule", "x |> f\ny |> g"
          Rejected, 15, "### 2. Another", "bad"
          RejectedCaught, 18, "### 2. Another", "worse"
          Untagged "fsharp", 21, "### 2. Another", "bare"
          Untagged "fsharp good", 24, "### 2. Another", "guess" ]
        found

/// <summary>
/// A document without a block has no fences.
/// </summary>
[<Fact>]
let ``a document without a block has no fences`` () =
    same [] (fences "# Title\n\ntext\n")
