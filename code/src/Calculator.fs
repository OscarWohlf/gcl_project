module Calculator
open Io.Calculator

open AST
open System

let rec evaluate (expr: expr) : Result<int, string> =
    // TODO: start here
    match expr with
    | Num(x : int) -> Ok x
    | PlusExpr(x : expr, y : expr) -> 
        match evaluate x with
        | Ok a -> match evaluate y with
                        | Ok b -> Ok (a+b)
                        | Error e -> failwith "Add Error"
        | Error e -> failwith "Error"
    | TimesExpr(x,y) ->
        match evaluate x with
        | Ok a -> match evaluate y with
                        | Ok b -> Ok (a*b)
                        | Error e -> failwith "Mult Error"
        | Error e -> failwith "Error"
    | MinusExpr(x, y) -> 
        match evaluate x with
        | Ok a -> match evaluate y with
                        | Ok b -> Ok (a-b)
                        | Error e -> failwith "Minus Error"
        | Error e -> failwith "Error"
    | DivExpr(x, y ) -> 
        match evaluate x with
        | Ok a -> match evaluate y with
                        | Ok 0 -> failwith "Division by 0"
                        | Ok b -> Ok (a/b)
                        | Error e -> failwith "Error"
        | Error e -> failwith "Error"
    | PowExpr(x, y) -> 
        match evaluate x with
        | Ok a -> match evaluate y with
                        | Ok (b : int) -> Ok (int(float(a)**float(b)))
                        | Error e -> failwith "Pow Error"
        | Error e -> failwith "Error"
    | UMinusExpr(x ) -> 
        match evaluate x with
        | Ok a -> Ok (-a)
        | Error e -> failwith "Error"
    | _ -> failwith "expression evaluator not yet implemented"

let analysis (input: Input) : Output =
    match Parser.parse Grammar.start_expression input.expression with
    | Ok ast ->
        Console.Error.WriteLine("> {0}", ast)
        match evaluate ast with
        | Ok result -> { result = result.ToString(); error = "" }
        | Error e -> { result = ""; error = String.Format("Evaluation error: {0}", e) }
    | Error e -> { result = ""; error = String.Format("Parse error: {0}", e) }
