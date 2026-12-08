module FSharpLint.Rules.FavourStaticEmptyFields

open FSharpLint.Framework
open FSharpLint.Framework.Suggestion
open FSharp.Compiler.Syntax
open FSharp.Compiler.Text
open FSharpLint.Framework.Ast
open FSharpLint.Framework.Rules

type private EmptyLiteralType =
    | EmptyStringLiteral
    | EmptyListLiteral
    | EmptyArrayLiteral

[<TailCall>]
let rec private processExpressions (errorsSoFar: array<WarningDetails>) (args: AstNodeRuleParams) (expressions: list<SynExpr>) =
    let getStaticEmptyErrorMessage (emptyLiteralType: EmptyLiteralType) =
        let errorMessageKey =
            match emptyLiteralType with
            | EmptyStringLiteral -> "RulesFavourStaticEmptyFieldsForString"
            | EmptyListLiteral -> "RulesFavourStaticEmptyFieldsForList"
            | EmptyArrayLiteral -> "RulesFavourStaticEmptyFieldsForArray"

        let formatError errorName =
            Resources.GetString errorName

        formatError errorMessageKey
    
    let generateError (fileContents: string) (range:FSharp.Compiler.Text.Range) (emptyLiteralType: EmptyLiteralType) =
        let suggestedFix = lazy(
            let replacementText =
                match emptyLiteralType with
                | EmptyStringLiteral -> "String.Empty"
                | EmptyListLiteral -> "List.Empty"
                | EmptyArrayLiteral -> "Array.empty"
            Some({ FromRange = range; FromText = fileContents; ToText = replacementText }))
        Array.singleton
            { Range = range
              Message = getStaticEmptyErrorMessage emptyLiteralType
              SuggestedFix = Some suggestedFix
              TypeChecks = List.Empty }

    match expressions with
    | SynExpr.Const(SynConst.String ("", _, range), _) :: tail -> 
        let errors =
            Array.append
                errorsSoFar
                (generateError args.FileContent range EmptyStringLiteral)
        processExpressions errors args tail
    | SynExpr.DotIndexedGet(_, indexArgs, _ , _) :: tail ->
        processExpressions errorsSoFar args (indexArgs :: tail)
    | SynExpr.DotIndexedSet(_, indexArgs, _ , _, _, _) :: tail ->
        processExpressions errorsSoFar args (indexArgs :: tail)
    | SynExpr.Paren(expr, _, _, _) :: tail ->
        processExpressions errorsSoFar args (expr :: tail)
    | SynExpr.Tuple(_, exprs, _, _) :: tail ->
        processExpressions errorsSoFar args (List.append exprs tail)
    | SynExpr.ArrayOrList(isArray, [], range) :: tail ->
        let emptyLiteralType =
            if isArray then EmptyArrayLiteral else EmptyListLiteral
        let errors =
            Array.append
                errorsSoFar
                (generateError args.FileContent range emptyLiteralType)
        processExpressions errors args tail
    | SynExpr.ArrayOrListComputed(_, expr, _) :: tail ->
        processExpressions errorsSoFar args (expr :: tail)
    | SynExpr.App(_, _, funcExpr, argExpr, _) :: tail ->
        processExpressions errorsSoFar args (List.append [ funcExpr; argExpr ] tail)
    | SynExpr.AnonRecd(_, _, recordFields, _, _) :: tail ->
        let fieldExpressions = 
            recordFields
            |> List.map (fun (_, _, expr) ->  expr)
        processExpressions errorsSoFar args (List.append fieldExpressions tail)
    | SynExpr.Record(_, _, synExprRecordFields, _) :: tail ->
        let mapping =
            function
            | SynExprRecordField(_, _, expr, _, _) -> expr
        let fieldExpressions = 
            synExprRecordFields
            |> List.choose mapping
        processExpressions errorsSoFar args (List.append fieldExpressions tail)
    | _ :: tail ->
        processExpressions errorsSoFar args tail
    | [] -> errorsSoFar

let private runner (args: AstNodeRuleParams) =
    let parentIndex = args.SyntaxArray.[args.NodeIndex].ParentIndex
    match args.AstNode with
    // The syntax array also represents else branches and lambda bodies with an extra node.
    | node when parentIndex <> args.NodeIndex && obj.ReferenceEquals(node, args.SyntaxArray.[parentIndex].Actual) ->
        Array.empty
    // Other expression children get their own rule invocation. Only descend manually
    // into record fields and index arguments, which the syntax array does not visit.
    | AstNode.Expression((SynExpr.Const _
                        | SynExpr.ArrayOrList _
                        | SynExpr.Record _
                        | SynExpr.AnonRecd _
                        | SynExpr.DotIndexedGet _
                        | SynExpr.DotIndexedSet _) as expr) ->
        processExpressions Array.empty args (List.singleton expr)
    | _ -> Array.empty


let rule =
    AstNodeRule
        {
            Name = "FavourStaticEmptyFields"
            Identifier = Identifiers.FavourStaticEmptyFields
            RuleConfig =
                {
                    AstNodeRuleConfig.Runner = runner
                    Cleanup = ignore
                }
        }
