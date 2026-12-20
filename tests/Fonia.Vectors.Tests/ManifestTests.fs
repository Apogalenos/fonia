module Fonia.Vectors.Tests.ManifestTests

open Xunit
open Fonia.Vectors

[<Literal>]
let private Zeros = "af5570f5a1810b7af78caf4bc70a660f0df51e42baf91d4de5b2328de0e83dfc"

[<Literal>]
let private Versions = "python=3.14.7 numpy=2.4.4 scipy=1.18.1 mpmath=1.4.1"

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// Writes one manifest line from its five fields.
/// </summary>
/// <param name="path">The path field.</param>
/// <param name="checksum">The checksum field.</param>
/// <param name="count">The count field.</param>
/// <param name="shape">The shape field.</param>
/// <param name="generator">The generator field.</param>
/// <returns>The five fields joined by tabs, without a line end.</returns>
let private line path checksum count shape generator =
    String.concat "\t" [ path; checksum; count; shape; generator ]

/// <summary>
/// A valid line for a path, of eight zero bytes: one element.
/// </summary>
/// <param name="path">The path field.</param>
/// <returns>The line.</returns>
let private validLine path = line path Zeros "1" "1" Versions

/// <summary>
/// The text of a manifest made of lines, each ended by a line feed.
/// </summary>
/// <param name="lines">The lines.</param>
/// <returns>The text.</returns>
let private textOf lines =
    lines |> List.map (fun each -> each + "\n") |> String.concat ""

/// <summary>
/// Fails the test when the text is not refused with the error.
/// </summary>
/// <param name="error">The error stated by hand.</param>
/// <param name="text">The manifest text.</param>
let private expectError error text = same (Error error) (Manifest.parse text)

/// <summary>
/// The entry the valid line of a path is read as.
/// </summary>
/// <param name="path">The path.</param>
/// <returns>The entry stated by hand.</returns>
let private validEntry path =
    { EntryPath = path
      EntryChecksum = Zeros
      EntryCount = 1
      EntryShape = [ 1 ]
      EntryGenerator = Versions }

/// <summary>
/// Two lines are read as two entries in file order.
/// </summary>
[<Fact>]
let ``two lines are read as two entries in file order`` () =
    let text =
        textOf [ line "a/b.f64" Zeros "12" "3x4" Versions; line "c.f64" Zeros "0" "0" "x=1" ]

    same
        (Ok
            [ { EntryPath = "a/b.f64"
                EntryChecksum = Zeros
                EntryCount = 12
                EntryShape = [ 3; 4 ]
                EntryGenerator = Versions }
              { EntryPath = "c.f64"
                EntryChecksum = Zeros
                EntryCount = 0
                EntryShape = [ 0 ]
                EntryGenerator = "x=1" } ])
        (Manifest.parse text)

/// <summary>
/// An empty text is an empty manifest.
/// </summary>
[<Fact>]
let ``an empty text is an empty manifest`` () = same (Ok []) (Manifest.parse "")

/// <summary>
/// A text whose last line has no line feed is refused.
/// </summary>
[<Fact>]
let ``a text without its final line feed is refused`` () =
    expectError FinalLineFeedMissing (validLine "a.f64")
    expectError FinalLineFeedMissing (textOf [ validLine "a.f64" ] + validLine "b.f64")

/// <summary>
/// A blank line, and lines with too few or too many fields, are refused with the line and the number found.
/// </summary>
[<Fact>]
let ``a line without five fields is refused with its number and the count found`` () =
    expectError (FieldCountWrong(2, 1)) (textOf [ validLine "a.f64"; "" ])
    expectError (FieldCountWrong(1, 4)) (textOf [ "a.f64\t" + Zeros + "\t1\t1" ])
    expectError (FieldCountWrong(1, 6)) (textOf [ validLine "a.f64" + "\textra" ])

/// <summary>
/// A path that is not a lowercase relative name with the extension is refused.
/// </summary>
[<Fact>]
let ``a path that is not a plain lowercase name with the extension is refused`` () =
    for path in
        [ ""; "../a.f64"; "/a.f64"; "a//b.f64"; "A.f64"; "a.f64x"; "a.f32"; ".f64"; "a/.f64"; "a/./b.f64"
          "a b.f64"; "a\\b.f64"; "a/../b.f64"; "é.f64"; "a.f64/" ] do
        expectError (PathInvalid(1, path)) (textOf [ validLine path ])

/// <summary>
/// Names of the allowed characters are accepted.
/// </summary>
[<Fact>]
let ``a path of lowercase letters, digits, hyphens, underscores and slashes is accepted`` () =
    same (Ok [ validEntry "a-b_c/d0/9.f64" ]) (Manifest.parse (textOf [ validLine "a-b_c/d0/9.f64" ]))

/// <summary>
/// A checksum that is not 64 lowercase hexadecimal digits is refused.
/// </summary>
[<Fact>]
let ``a checksum that is not sixty-four lowercase hexadecimal digits is refused`` () =
    for checksum in
        [ ""; Zeros.Substring 1; Zeros + "0"; Zeros.ToUpperInvariant(); "g" + Zeros.Substring 1; " " + Zeros.Substring 1 ] do
        expectError (ChecksumInvalid(1, checksum)) (textOf [ line "a.f64" checksum "1" "1" Versions ])

/// <summary>
/// A count that is not a plain non-negative decimal number in the range of an int is refused.
/// </summary>
[<Fact>]
let ``a count that is not a plain decimal number is refused`` () =
    for count in [ ""; "+1"; "-1"; "01"; "1.0"; "1e2"; "2147483648"; " 1"; "0x1"; "00"; "١" ] do
        expectError (CountInvalid(1, count)) (textOf [ line "a.f64" Zeros count "1" Versions ])

/// <summary>
/// A shape that is not sizes joined by x is refused.
/// </summary>
[<Fact>]
let ``a shape that is not plain sizes joined by a lowercase x is refused`` () =
    for shape in [ ""; "3x"; "x3"; "3x4x"; "3X4"; "-1"; "03"; "0x"; "3 x4"; "3,4"; "2147483648"; "1xx1" ] do
        expectError (ShapeInvalid(1, shape)) (textOf [ line "a.f64" Zeros "1" shape Versions ])

/// <summary>
/// A count that is not the product of the shape is refused, including a product that wraps around.
/// </summary>
[<Fact>]
let ``a count that is not the product of the shape is refused`` () =
    expectError (CountShapeDiffer(1, 12, [ 3; 5 ])) (textOf [ line "a.f64" Zeros "12" "3x5" Versions ])
    expectError (CountShapeDiffer(1, 0, [ 3 ])) (textOf [ line "a.f64" Zeros "0" "3" Versions ])
    expectError (CountShapeDiffer(1, 1, [ 0 ])) (textOf [ line "a.f64" Zeros "1" "0" Versions ])

    expectError
        (CountShapeDiffer(1, 0, [ 65536; 65536; 65536; 65536 ]))
        (textOf [ line "a.f64" Zeros "0" "65536x65536x65536x65536" Versions ])

    expectError
        (CountShapeDiffer(1, 0, [ 65536; 65536 ]))
        (textOf [ line "a.f64" Zeros "0" "65536x65536" Versions ])

/// <summary>
/// Shapes with a product equal to the count are accepted, one dimension of size one and zero included.
/// </summary>
[<Fact>]
let ``shapes whose product is the count are accepted`` () =
    same
        (Ok [ { validEntry "a.f64" with EntryCount = 12; EntryShape = [ 12; 1 ] } ])
        (Manifest.parse (textOf [ line "a.f64" Zeros "12" "12x1" Versions ]))

    same
        (Ok [ { validEntry "a.f64" with EntryCount = 0; EntryShape = [ 5; 0; 7 ] } ])
        (Manifest.parse (textOf [ line "a.f64" Zeros "0" "5x0x7" Versions ]))

    same
        (Ok [ { validEntry "a.f64" with EntryCount = 0; EntryShape = [ 65536; 65536; 0 ] } ])
        (Manifest.parse (textOf [ line "a.f64" Zeros "0" "65536x65536x0" Versions ]))

/// <summary>
/// A generator field that is empty, has a carriage return or a non-ASCII character is refused.
/// </summary>
[<Fact>]
let ``a generator field that is empty or not printable ASCII is refused`` () =
    for generator in [ ""; "python=3\r"; "pythön=3"; "a\u0001b"; "a\u007fb" ] do
        expectError (GeneratorInvalid(1, generator)) (textOf [ line "a.f64" Zeros "1" "1" generator ])

/// <summary>
/// A manifest written with carriage returns is refused, not silently read.
/// </summary>
[<Fact>]
let ``a manifest with carriage return line ends is refused`` () =
    expectError (GeneratorInvalid(1, Versions + "\r")) (validLine "a.f64" + "\r\n")

/// <summary>
/// Paths must ascend strictly in code-point order; a repeated path is refused.
/// </summary>
[<Fact>]
let ``paths must ascend strictly in code point order`` () =
    let ordered = [ "a-b.f64"; "a.f64"; "a/b.f64"; "ab.f64" ]
    same (Ok(ordered |> List.map validEntry)) (Manifest.parse (textOf (ordered |> List.map validLine)))
    expectError (PathsNotAscending(2, "a.f64")) (textOf [ validLine "b.f64"; validLine "a.f64" ])
    expectError (PathsNotAscending(2, "a.f64")) (textOf [ validLine "a.f64"; validLine "a.f64" ])
    expectError (PathsNotAscending(2, "a-b.f64")) (textOf [ validLine "a/b.f64"; validLine "a-b.f64" ])
    expectError (PathsNotAscending(3, "a.f64")) (textOf [ validLine "a.f64"; validLine "b.f64"; validLine "a.f64" ])

/// <summary>
/// The line number reported is that of the first faulty line, and fields are judged in order.
/// </summary>
[<Fact>]
let ``the first fault is reported with its line, fields judged in order`` () =
    expectError (CountInvalid(3, "x")) (textOf [ validLine "a.f64"; validLine "b.f64"; line "c.f64" Zeros "x" "y" "" ])
    expectError (PathInvalid(1, "A")) (textOf [ line "A" "bad" "x" "y" "" ])
    expectError (ChecksumInvalid(1, "bad")) (textOf [ line "a.f64" "bad" "x" "y" "" ])
    expectError (CountInvalid(1, "x")) (textOf [ line "a.f64" Zeros "x" "y" "" ])
    expectError (ShapeInvalid(1, "y")) (textOf [ line "a.f64" Zeros "1" "y" "" ])
    expectError (CountShapeDiffer(1, 1, [ 2 ])) (textOf [ line "a.f64" Zeros "1" "2" "" ])
