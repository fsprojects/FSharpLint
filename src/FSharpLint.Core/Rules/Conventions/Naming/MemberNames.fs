module FSharpLint.Rules.MemberNames

open FSharp.Compiler.Syntax
open FSharp.Compiler.SyntaxTrivia
open FSharpLint.Framework.Ast
open FSharpLint.Framework.AstInfo
open FSharpLint.Framework.Rules
open FSharpLint.Rules.Helper.Naming

let rule config =
    let getIdentifiers (args:AstNodeRuleParams) =
        let getMemberIdents _ =  function
            | SynPat.LongIdent(longIdent, _, _, _, _, _) ->
                match List.tryLast longIdent.LongIdent with
                | Some(ident) when ident.idText.StartsWith "op_" ->
                    // Ignore members prefixed with op_, they are a special case used for operator overloading.
                    Array.empty
                | None -> Array.empty
                | Some ident -> Array.singleton (ident, ident.idText, None)
            | _ -> Array.empty

        let isImplementingInterface parents =
            List.exists (function
                | AstNode.MemberDefinition (SynMemberDefn.Interface _) -> true
                | _ -> false) parents

        // An overriding member has to keep the name of the member it overrides.
        let isOverride (trivia: SynBindingTrivia) =
            match trivia.LeadingKeyword with
            | SynLeadingKeyword.Override _ -> true
            | _ -> false

        match args.AstNode with
        | AstNode.Binding(SynBinding(_, _, _, _, attributes, _, valData, pattern, _, _, _, _, trivia)) ->
            let parents = args.GetParents 3
            if not (isLiteral attributes) && not (isImplementingInterface parents) && not (isOverride trivia) then
                match identifierTypeFromValData valData with
                | Member | Property ->
                    getPatternIdents AccessControlLevel.Private getMemberIdents true pattern
                | _ -> Array.empty
            else
                Array.empty
        | AstNode.MemberDefinition(memberDef) ->
            match memberDef with
            | SynMemberDefn.AbstractSlot(SynValSig(_, SynIdent(identifier, _), _, _, _, _, _, _, _, _, _, _), _, _, _) ->
                match args.GetParents 1 with
                // The compiler generates the Invoke slot for a delegate declaration.
                | [ AstNode.TypeDefinition(SynTypeDefn(typeRepr = SynTypeDefnRepr.ObjectModel(kind = SynTypeDefnKind.Delegate _))) ] ->
                    Array.empty
                | _ -> Array.singleton (identifier, identifier.idText, None)
            | _ -> Array.empty
        | _ -> Array.empty

    { Name = "MemberNames"
      Identifier = Identifiers.MemberNames
      RuleConfig = { NamingRuleConfig.Config = config; GetIdentifiersToCheck = getIdentifiers } }
    |> toAstNodeRule
    |> AstNodeRule