module Fonia.Primitives.Tests.TailCallTests

open System
open System.Reflection
open System.Reflection.Emit
open Xunit

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value the test states.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

let private opcodes =
    typeof<OpCodes>.GetFields(BindingFlags.Public ||| BindingFlags.Static)
    |> Array.map (fun field -> unbox<OpCode> (field.GetValue null))

let private operandKinds =
    opcodes |> Array.map (fun opcode -> int (uint16 opcode.Value), opcode.OperandType) |> Map.ofArray

let private tailCode = int (uint16 OpCodes.Tailcall.Value)

let private fixedOperandSizes =
    [ OperandType.InlineNone, 0
      OperandType.ShortInlineBrTarget, 1
      OperandType.ShortInlineI, 1
      OperandType.ShortInlineVar, 1
      OperandType.InlineVar, 2
      OperandType.InlineBrTarget, 4
      OperandType.InlineField, 4
      OperandType.InlineI, 4
      OperandType.InlineMethod, 4
      OperandType.InlineSig, 4
      OperandType.InlineString, 4
      OperandType.InlineTok, 4
      OperandType.InlineType, 4
      OperandType.ShortInlineR, 4
      OperandType.InlineI8, 8
      OperandType.InlineR, 8 ]
    |> Map.ofList

/// <summary>
/// The size of the operand that follows an opcode.
/// </summary>
/// <param name="il">The bytes of the method body.</param>
/// <param name="at">The index of the first operand byte.</param>
/// <param name="kind">The operand type of the opcode.</param>
/// <returns>The number of operand bytes, which for a switch includes its table.</returns>
let private operandSize il at kind =
    match kind with
    | OperandType.InlineSwitch when at + 4 <= Array.length il -> 4 + 4 * BitConverter.ToInt32(il, at)
    | OperandType.InlineSwitch -> Array.length il
    | _ -> Map.tryFind kind fixedOperandSizes |> Option.defaultValue 0

/// <summary>
/// The number of `tail.` prefixes in the instructions of a method body, found by decoding each instruction so that an
/// operand which happens to hold the bytes of the prefix is not counted.
/// </summary>
/// <param name="il">The bytes of the method body.</param>
/// <param name="index">The index of the next instruction.</param>
/// <param name="found">The prefixes counted so far.</param>
/// <returns>The number of prefixes.</returns>
/// <remarks>
/// Decoding stops at the first byte that is no opcode; a body of the runtime's own compiler never has one.
/// </remarks>
[<TailCall>]
let rec private prefixesFrom il index found =
    match index >= Array.length il with
    | true -> found
    | false ->
        let code, width =
            match Array.item index il with
            | 0xFEuy when index + 1 < Array.length il -> 0xFE00 ||| int (Array.item (index + 1) il), 2
            | single -> int single, 1

        match Map.tryFind code operandKinds with
        | None -> found
        | Some kind ->
            let next = index + width + operandSize il (index + width) kind
            prefixesFrom il next (found + (if code = tailCode then 1 else 0))

let private inspected =
    Assembly.GetExecutingAssembly() :: ([ "Fonia.Kernels"; "Fonia.Primitives"; "Fonia.Analysis"; "Fonia.Vectors" ] |> List.map Assembly.Load)

/// <summary>
/// The methods and constructors of the inspected assemblies that carry a `tail.` prefix.
/// </summary>
/// <returns>The full names of the methods with the number of prefixes of each.</returns>
let private methodsWithTailPrefix () =
    let flags = BindingFlags.Public ||| BindingFlags.NonPublic ||| BindingFlags.Static ||| BindingFlags.Instance ||| BindingFlags.DeclaredOnly

    inspected
    |> List.collect (fun assembly -> assembly.GetTypes() |> Array.toList)
    |> List.collect (fun declaring ->
        Array.append
            (declaring.GetMethods flags |> Array.map (fun methodInfo -> $"{declaring.FullName}.{methodInfo.Name}", Option.ofObj (methodInfo.GetMethodBody())))
            (declaring.GetConstructors flags |> Array.map (fun constructor -> $"{declaring.FullName}.{constructor.Name}", Option.ofObj (constructor.GetMethodBody())))
        |> Array.toList)
    |> List.choose (fun (name, body) -> body |> Option.map (fun present -> name, prefixesFrom (present.GetILAsByteArray()) 0 0))
    |> List.filter (fun (_, count) -> count > 0)
    |> List.map (fun (name, count) -> $"{name}: {count}")

/// <summary>
/// The decoder counts the prefix in a hand-built body, and does not count the bytes of the prefix inside an operand.
/// </summary>
[<Fact>]
let ``the decoder finds a tail prefix and ignores the same bytes in an operand`` () =
    let withPrefix = [| 0xFEuy; 0x14uy; 0x28uy; 1uy; 0uy; 0uy; 10uy; 0x2Auy |]
    let inOperand = [| 0x20uy; 0xFEuy; 0x14uy; 0uy; 0uy; 0x2Auy |]
    let inSwitch = [| 0x45uy; 1uy; 0uy; 0uy; 0uy; 0xFEuy; 0x14uy; 0uy; 0uy; 0x2Auy |]
    same 1 (prefixesFrom withPrefix 0 0)
    same 0 (prefixesFrom inOperand 0 0)
    same 0 (prefixesFrom inSwitch 0 0)
    same 0 (prefixesFrom [||] 0 0)

/// <summary>
/// No method of the engine's assemblies, or of this test assembly, carries a `tail.` prefix: the runtime's helper for a
/// tail call with many arguments once made a kernel call silently do nothing (P2.S08a, PITFALLS).
/// </summary>
[<Fact>]
let ``no method of the built assemblies carries a tail prefix`` () =
    same 5 (List.length inspected)
    same [] (methodsWithTailPrefix ())
