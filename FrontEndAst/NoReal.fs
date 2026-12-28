/// GitHub 447: with -noReal the generated C code must not mention REAL (float, double, asn1Real, math.h, float.h), so
/// a grammar that needs it is rejected at the place that does: a type or a value of type REAL, or a number with a
/// decimal point in an ACN present-when expression.
module NoReal

open FsUtils
open CommonTypes
open AcnGenericTypes
open Asn1AcnAst

let rec private realConstants (e:AcnExpression) : SrcLoc list =
    match e with
    | RealConstantExp d -> [d.Location]
    | IntegerConstantExp _ | AcnIntegerConstExp _ | BooleanConstantExp _ | Asn1LongField _ -> []
    | NotUnaryExpression (_, e1) | MinusUnaryExpression (_, e1) -> realConstants e1
    | AdditionExpression (_, e1, e2) | SubtractionExpression (_, e1, e2) | MultiplicationExpression (_, e1, e2)
    | DivisionExpression (_, e1, e2) | ModuloExpression (_, e1, e2) | LessThanEqualExpression (_, e1, e2)
    | LessThanExpression (_, e1, e2) | GreaterThanEqualExpression (_, e1, e2) | GreaterThanExpression (_, e1, e2)
    | EqualExpression (_, e1, e2) | NotEqualExpression (_, e1, e2) | AndExpression (_, e1, e2) | OrExpression (_, e1, e2) ->
        realConstants e1 @ realConstants e2

let private typeMessage = "The type REAL cannot be used with the option -noReal"
let private constantMessage = "A number with a decimal point cannot be used in a present-when expression with the option -noReal"

/// The places of a type that need REAL. A reference is entered, too: the ACN specification at its use can have a
/// present-when expression of its own.
let rec private findInType (t:Asn1Type) : (SrcLoc * string) list =
    match t.Kind with
    | Real _ -> [(t.Location, typeMessage)]
    | Integer _ | IA5String _ | NumericString _ | OctetString _ | TimeType _ | NullType _ | BitString _ | Boolean _
    | Enumerated _ | ObjectIdentifier _ -> []
    | ReferenceType rf -> findInType rf.resolvedType
    | SequenceOf o -> findInType o.child
    | Choice o     -> o.children |> List.collect (fun c -> findInType c.Type)
    | Sequence o   ->
        o.children |> List.collect (fun c ->
            match c with
            | AcnChild _  -> []     // no ACN field is a REAL
            | Asn1Child a ->
                let inExpression =
                    match a.Optionality with
                    | Some (Optional opt) ->
                        match opt.acnPresentWhen with
                        | Some (PresenceWhenBoolExpression exp) -> realConstants exp |> List.map (fun l -> l, constantMessage)
                        | Some (PresenceWhenBool _) | None      -> []
                    | Some AlwaysAbsent | Some AlwaysPresent | None -> []
                inExpression @ findInType a.Type)

/// The front-end check (-noReal with -c): the first place that needs REAL is a located user error
let checkAst (r:AstRoot) =
    let modules = r.Files |> List.collect (fun f -> f.Modules)
    let types =
        modules |> List.collect (fun m ->
            (m.TypeAssignments |> List.map (fun tas -> tas.Type)) @ (m.ValueAssignments |> List.map (fun vas -> vas.Type)))
    match types |> List.collect findInType with
    | []            -> ()
    | (l, msg) :: _ -> raise (SemanticError (l, msg))
