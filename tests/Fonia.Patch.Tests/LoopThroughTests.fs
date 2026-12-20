module Fonia.Patch.Tests.LoopThroughTests

open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value written by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// Fails the test when a patch is not the table written by hand.
/// </summary>
/// <param name="inputs">The number of inputs written by hand.</param>
/// <param name="outputs">The outputs written by hand.</param>
/// <param name="nodes">The nodes written by hand.</param>
/// <param name="patch">The patch the code produced.</param>
let private tableIs inputs outputs nodes patch =
    same inputs (Patch.inputCount patch)
    same outputs (Patch.outputs patch)
    same nodes (Patch.nodes patch)

let private throughRange = LoopThrough.ModulatedDelay(real64 (4.0 / 48000.0), real64 (12.0 / 48000.0))

/// <summary>
/// The delay a loop through the range 4 to 12 samples makes, as a primitive.
/// </summary>
/// <param name="name">The name of the delay's key.</param>
/// <returns>The primitive.</returns>
let private rangeDelay name = Prim.ModulatedDelay(key name, real64 (4.0 / 48000.0), real64 (12.0 / 48000.0))

/// <summary>
/// The body's input zero is the delayed signal and its input one the position, which stays an input of the loop.
/// </summary>
[<Fact>]
let ``a recursion through a modulated delay reads the delayed signal and the position from the first two inputs`` () =
    tableIs
        1
        [ 2 ]
        [ node (Prim.Input 0) []
          node (rangeDelay "k/0") [ 2; 0 ]
          node Prim.Add [ 1; 0 ] ]
        (Operators.recursion (key "k") throughRange Patch.add)

/// <summary>
/// A body that never reads its position still gets one: the loop makes the input it needs.
/// </summary>
[<Fact>]
let ``a recursion through a modulated delay makes the position input a body does not read`` () =
    let gained =
        settled
            { Draft.Inputs = 2
              Outputs = [ 1 ]
              Nodes = [ node (Prim.Input 0) []; node (Prim.Gain(real32 0.5f)) [ 0 ] ] }

    tableIs
        1
        [ 2 ]
        [ node (Prim.Input 0) []
          node (rangeDelay "k/0") [ 2; 0 ]
          node (Prim.Gain(real32 0.5f)) [ 1 ] ]
        (Operators.recursion (key "k") throughRange gained)

    let reading =
        settled
            { Draft.Inputs = 2
              Outputs = [ 0 ]
              Nodes = [ node (Prim.Input 0) [] ] }

    tableIs 1 [ 1 ] [ node (Prim.Input 0) []; node (rangeDelay "k/0") [ 1; 0 ] ] (Operators.recursion (key "k") throughRange reading)

/// <summary>
/// The inputs after the position are renumbered down by one, the position becomes the loop's first input, and every output is kept.
/// </summary>
[<Fact>]
let ``a recursion through a modulated delay consumes one input and keeps every output`` () =
    let wide =
        settled
            { Draft.Inputs = 4
              Outputs = [ 5; 4; 3 ]
              Nodes =
                [ node (Prim.Input 0) []
                  node (Prim.Input 1) []
                  node (Prim.Input 2) []
                  node (Prim.Input 3) []
                  node Prim.Add [ 0; 1 ]
                  node Prim.Add [ 2; 3 ]
                  node Prim.Multiply [ 4; 5 ] ] }

    let looped = Operators.recursion (key "k") throughRange wide
    same 3 (Patch.inputCount looped)
    same 3 (Patch.outputCount looped)

    let ports =
        Patch.nodes looped
        |> List.choose (fun each -> Prim.portOf each.Prim)
        |> List.sort

    same [ 0; 1; 2 ] ports

    let delays = Patch.nodes looped |> List.filter (fun each -> each.Prim.IsModulatedDelay)
    same [ node (rangeDelay "k/0") (List.item 0 delays).Sources ] delays

/// <summary>
/// With fewer than two inputs or no output the loop has no delay and no position to close with, and the body is returned as it is; an unread delayed signal has no delay.
/// </summary>
[<Fact>]
let ``a recursion through a modulated delay with nothing to close is the body`` () =
    let source = Patch.constant 1.0f
    same source (Operators.recursion (key "k") throughRange source)
    same Patch.empty (Operators.recursion (key "k") throughRange Patch.empty)
    same Patch.wire (Operators.recursion (key "k") throughRange Patch.wire)
    same (Patch.gain 2.0f) (Operators.recursion (key "k") throughRange (Patch.gain 2.0f))

    let noOutput = settled { Draft.Inputs = 2; Outputs = []; Nodes = [ node (Prim.Input 0) []; node (Prim.Input 1) [] ] }
    same noOutput (Operators.recursion (key "k") throughRange noOutput)

    let unread =
        settled
            { Draft.Inputs = 2
              Outputs = [ 0 ]
              Nodes = [ node (Prim.Input 1) [] ] }

    tableIs 1 [ 0 ] [ node (Prim.Input 0) [] ] (Operators.recursion (key "k") throughRange unread)

/// <summary>
/// The delay is named from the loop's key by its part zero, and takes the next copy where the body already holds that key.
/// </summary>
[<Fact>]
let ``a recursion through a modulated delay names its delay from the key and avoids a taken key`` () =
    let keysOf patch =
        Patch.nodes patch |> List.choose (fun each -> Prim.keyOf each.Prim)

    same [ key "k/0" ] (keysOf (Operators.recursion (key "k") throughRange Patch.add))

    let taken = Operators.sequence (Operators.alongside (Patch.delay (key "k/0") (3.0 / 48000.0)) Patch.wire) Patch.add

    same
        (Set.ofList [ key "k/0"; NodeKey.nextCopy (key "k/0") ])
        (Set.ofList (keysOf (Operators.recursion (key "k") throughRange taken)))

/// <summary>
/// The patches the operators build through a modulated delay are canonical: settling their table again changes nothing.
/// </summary>
[<Fact>]
let ``a recursion through a modulated delay builds a canonical table`` () =
    let looped = Operators.recursion (key "k") throughRange Patch.add
    same (Ok looped) (Patch.ofDraft (draftOf looped))

/// <summary>
/// The projection of one input out of a bundle.
/// </summary>
[<Fact>]
let ``a selection has the inputs of the count and the one input as its output`` () =
    tableIs 2 [ 0 ] [ node (Prim.Input 1) [] ] (Patch.select 2 1)
    tableIs 3 [ 0 ] [ node (Prim.Input 0) [] ] (Patch.select 3 0)
    tableIs 1 [ 0 ] [ node (Prim.Input 0) [] ] (Patch.select 1 0)
    same Patch.wire (Patch.select 1 0)

/// <summary>
/// A selection of nothing is total: an index outside the inputs, or no input at all, gives a patch with no output, and a negative count is no input.
/// </summary>
[<Fact>]
let ``a selection outside the inputs has no output`` () =
    tableIs 2 [] [] (Patch.select 2 2)
    tableIs 2 [] [] (Patch.select 2 -1)
    tableIs 0 [] [] (Patch.select 0 0)
    tableIs 0 [] [] (Patch.select -3 0)
    tableIs 1 [] [] (Patch.select 1 5)

/// <summary>
/// A selection after a patch keeps one of its outputs and leaves its inputs as they were.
/// </summary>
[<Fact>]
let ``a selection after a patch keeps the one output`` () =
    let pair = Operators.alongside (Patch.gain 2.0f) (Patch.gain 3.0f)

    tableIs
        2
        [ 3 ]
        [ node (Prim.Input 0) []; node (Prim.Input 1) []; node (Prim.Gain(real32 2.0f)) [ 0 ]; node (Prim.Gain(real32 3.0f)) [ 1 ] ]
        (Operators.sequence pair (Patch.select 2 1))
