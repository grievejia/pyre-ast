open Base

module Position = struct
  type t = { line : int; column : int } [@@deriving sexp, compare, hash, make]
end

module Location = struct
  type t = { start : Position.t; stop : Position.t } [@@deriving sexp, compare, hash, make]
end

module Identifier = struct
  type t = string [@@deriving sexp, compare, hash]

  let make x () = x
  let to_string x = x
end

module Constant = struct
  type t =
    | None
    | False
    | True
    | Ellipsis
    | Integer of int
    | BigInteger of string
    | Float of float
    | Complex of float
    | String of string
    | ByteString of string
  [@@deriving sexp, compare, hash]

  let make_none () = None
  let make_false () = False
  let make_true () = True
  let make_ellipsis () = Ellipsis
  let make_integer i = Integer i
  let make_big_integer i = BigInteger i
  let make_float f = Float f
  let make_complex c = Complex c
  let make_string s = String s
  let make_byte_string s = ByteString s
end

module ExpressionContext = struct
  type t = Load | Store | Del [@@deriving sexp, compare, hash]

  let make_load () = Load
  let make_store () = Store
  let make_del () = Del
end

module BooleanOperator = struct
  type t = And | Or [@@deriving sexp, compare, hash]

  let make_and () = And
  let make_or () = Or
end

module BinaryOperator = struct
  type t =
    | Add
    | Sub
    | Mult
    | MatMult
    | Div
    | Mod
    | Pow
    | LShift
    | RShift
    | BitOr
    | BitXor
    | BitAnd
    | FloorDiv
  [@@deriving sexp, compare, hash]

  let make_add () = Add
  let make_sub () = Sub
  let make_mult () = Mult
  let make_matmult () = MatMult
  let make_div () = Div
  let make_mod () = Mod
  let make_pow () = Pow
  let make_lshift () = LShift
  let make_rshift () = RShift
  let make_bitor () = BitOr
  let make_bitxor () = BitXor
  let make_bitand () = BitAnd
  let make_floordiv () = FloorDiv
end

module UnaryOperator = struct
  type t = Invert | Not | UAdd | USub [@@deriving sexp, compare, hash]

  let make_invert () = Invert
  let make_not () = Not
  let make_uadd () = UAdd
  let make_usub () = USub
end

module ComparisonOperator = struct
  type t = Eq | NotEq | Lt | Lte | Gt | Gte | Is | IsNot | In | NotIn
  [@@deriving sexp, compare, hash]

  let make_eq () = Eq
  let make_noteq () = NotEq
  let make_lt () = Lt
  let make_lte () = Lte
  let make_gt () = Gt
  let make_gte () = Gte
  let make_is () = Is
  let make_isnot () = IsNot
  let make_in () = In
  let make_notin () = NotIn
end

module ImportAlias = struct
  type t = { location : Location.t; name : Identifier.t; asname : Identifier.t option }
  [@@deriving sexp, compare, hash, make]
end

module rec Comprehension : sig
  type t = { target : Expression.t; iter : Expression.t; ifs : Expression.t list; is_async : bool }
  [@@deriving sexp, compare, hash, make]
end = struct
  type t = { target : Expression.t; iter : Expression.t; ifs : Expression.t list; is_async : bool }
  [@@deriving sexp, compare, hash, make]
end

and Keyword : sig
  type t = { location : Location.t; arg : Identifier.t option; value : Expression.t }
  [@@deriving sexp, compare, hash, make]
end = struct
  type t = { location : Location.t; arg : Identifier.t option; value : Expression.t }
  [@@deriving sexp, compare, hash, make]
end

and Argument : sig
  type t = {
    location : Location.t;
    identifier : Identifier.t;
    annotation : Expression.t option;
    type_comment : string option;
  }
  [@@deriving sexp, compare, hash, make]
end = struct
  type t = {
    location : Location.t;
    identifier : Identifier.t;
    annotation : Expression.t option;
    type_comment : string option;
  }
  [@@deriving sexp, compare, hash, make]
end

and Arguments : sig
  type t = {
    posonlyargs : Argument.t list;
    args : Argument.t list;
    vararg : Argument.t option;
    kwonlyargs : Argument.t list;
    kw_defaults : Expression.t option list;
    kwarg : Argument.t option;
    defaults : Expression.t list;
  }
  [@@deriving sexp, compare, hash, make]
end = struct
  type t = {
    posonlyargs : Argument.t list;
    args : Argument.t list;
    vararg : Argument.t option;
    kwonlyargs : Argument.t list;
    kw_defaults : Expression.t option list;
    kwarg : Argument.t option;
    defaults : Expression.t list;
  }
  [@@deriving sexp, compare, hash, make]
end

and Expression : sig
  type t =
    | BoolOp of { location : Location.t; op : BooleanOperator.t; values : t list }
    | NamedExpr of { location : Location.t; target : t; value : t }
    | BinOp of { location : Location.t; left : t; op : BinaryOperator.t; right : t }
    | UnaryOp of { location : Location.t; op : UnaryOperator.t; operand : t }
    | Lambda of { location : Location.t; args : Arguments.t; body : t }
    | IfExp of { location : Location.t; test : t; body : t; orelse : t }
    | Dict of { location : Location.t; keys : t option list; values : t list }
    | Set of { location : Location.t; elts : t list }
    | ListComp of { location : Location.t; elt : t; generators : Comprehension.t list }
    | SetComp of { location : Location.t; elt : t; generators : Comprehension.t list }
    | DictComp of { location : Location.t; key : t; value : t; generators : Comprehension.t list }
    | GeneratorExp of { location : Location.t; elt : t; generators : Comprehension.t list }
    | Await of { location : Location.t; value : t }
    | Yield of { location : Location.t; value : t option }
    | YieldFrom of { location : Location.t; value : t }
    | Compare of {
        location : Location.t;
        left : t;
        ops : ComparisonOperator.t list;
        comparators : t list;
      }
    | Call of { location : Location.t; func : t; args : t list; keywords : Keyword.t list }
    | FormattedValue of {
        location : Location.t;
        value : t;
        conversion : int;
        format_spec : t option;
      }
    | JoinedStr of { location : Location.t; values : t list }
    | Constant of { location : Location.t; value : Constant.t; kind : string option }
    | Attribute of {
        location : Location.t;
        value : t;
        attr : Identifier.t;
        ctx : ExpressionContext.t;
      }
    | Subscript of { location : Location.t; value : t; slice : t; ctx : ExpressionContext.t }
    | Starred of { location : Location.t; value : t; ctx : ExpressionContext.t }
    | Name of { location : Location.t; id : Identifier.t; ctx : ExpressionContext.t }
    | List of { location : Location.t; elts : t list; ctx : ExpressionContext.t }
    | Tuple of { location : Location.t; elts : t list; ctx : ExpressionContext.t }
    | Slice of { location : Location.t; lower : t option; upper : t option; step : t option }
  [@@deriving sexp, compare, hash, make]
end = struct
  type t =
    | BoolOp of { location : Location.t; op : BooleanOperator.t; values : t list }
    | NamedExpr of { location : Location.t; target : t; value : t }
    | BinOp of { location : Location.t; left : t; op : BinaryOperator.t; right : t }
    | UnaryOp of { location : Location.t; op : UnaryOperator.t; operand : t }
    | Lambda of { location : Location.t; args : Arguments.t; body : t }
    | IfExp of { location : Location.t; test : t; body : t; orelse : t }
    | Dict of { location : Location.t; keys : t option list; values : t list }
    | Set of { location : Location.t; elts : t list }
    | ListComp of { location : Location.t; elt : t; generators : Comprehension.t list }
    | SetComp of { location : Location.t; elt : t; generators : Comprehension.t list }
    | DictComp of { location : Location.t; key : t; value : t; generators : Comprehension.t list }
    | GeneratorExp of { location : Location.t; elt : t; generators : Comprehension.t list }
    | Await of { location : Location.t; value : t }
    | Yield of { location : Location.t; value : t option }
    | YieldFrom of { location : Location.t; value : t }
    | Compare of {
        location : Location.t;
        left : t;
        ops : ComparisonOperator.t list;
        comparators : t list;
      }
    | Call of { location : Location.t; func : t; args : t list; keywords : Keyword.t list }
    | FormattedValue of {
        location : Location.t;
        value : t;
        conversion : int;
        format_spec : t option;
      }
    | JoinedStr of { location : Location.t; values : t list }
    | Constant of { location : Location.t; value : Constant.t; kind : string option }
    | Attribute of {
        location : Location.t;
        value : t;
        attr : Identifier.t;
        ctx : ExpressionContext.t;
      }
    | Subscript of { location : Location.t; value : t; slice : t; ctx : ExpressionContext.t }
    | Starred of { location : Location.t; value : t; ctx : ExpressionContext.t }
    | Name of { location : Location.t; id : Identifier.t; ctx : ExpressionContext.t }
    | List of { location : Location.t; elts : t list; ctx : ExpressionContext.t }
    | Tuple of { location : Location.t; elts : t list; ctx : ExpressionContext.t }
    | Slice of { location : Location.t; lower : t option; upper : t option; step : t option }
  [@@deriving sexp, compare, hash, make]
end

module WithItem = struct
  type t = { context_expr : Expression.t; optional_vars : Expression.t option }
  [@@deriving sexp, compare, hash, make]
end

module TypeParam = struct
  type t =
    | TypeVar of { location : Location.t; name : Identifier.t; bound : Expression.t option }
    | ParamSpec of { location : Location.t; name : Identifier.t }
    | TypeVarTuple of { location : Location.t; name : Identifier.t }
  [@@deriving sexp, compare, hash, make]
end

module rec ExceptionHandler : sig
  type t = {
    location : Location.t;
    type_ : Expression.t option;
    name : Identifier.t option;
    body : Statement.t list;
  }
  [@@deriving sexp, compare, hash, make]
end = struct
  type t = {
    location : Location.t;
    type_ : Expression.t option;
    name : Identifier.t option;
    body : Statement.t list;
  }
  [@@deriving sexp, compare, hash, make]
end

and MatchCase : sig
  type t = { pattern : Pattern.t; guard : Expression.t option; body : Statement.t list }
  [@@deriving sexp, compare, hash, make]
end = struct
  type t = { pattern : Pattern.t; guard : Expression.t option; body : Statement.t list }
  [@@deriving sexp, compare, hash, make]
end

and Pattern : sig
  type t =
    | MatchValue of { location : Location.t; value : Expression.t }
    | MatchSingleton of { location : Location.t; value : Constant.t }
    | MatchSequence of { location : Location.t; patterns : t list }
    | MatchMapping of {
        location : Location.t;
        keys : Expression.t list;
        patterns : t list;
        rest : Identifier.t option;
      }
    | MatchClass of {
        location : Location.t;
        cls : Expression.t;
        patterns : t list;
        kwd_attrs : Identifier.t list;
        kwd_patterns : t list;
      }
    | MatchStar of { location : Location.t; name : Identifier.t option }
    | MatchAs of { location : Location.t; pattern : t option; name : Identifier.t option }
    | MatchOr of { location : Location.t; patterns : t list }
  [@@deriving sexp, compare, hash, make]
end = struct
  type t =
    | MatchValue of { location : Location.t; value : Expression.t }
    | MatchSingleton of { location : Location.t; value : Constant.t }
    | MatchSequence of { location : Location.t; patterns : t list }
    | MatchMapping of {
        location : Location.t;
        keys : Expression.t list;
        patterns : t list;
        rest : Identifier.t option;
      }
    | MatchClass of {
        location : Location.t;
        cls : Expression.t;
        patterns : t list;
        kwd_attrs : Identifier.t list;
        kwd_patterns : Pattern.t list;
      }
    | MatchStar of { location : Location.t; name : Identifier.t option }
    | MatchAs of { location : Location.t; pattern : Pattern.t option; name : Identifier.t option }
    | MatchOr of { location : Location.t; patterns : Pattern.t list }
  [@@deriving sexp, compare, hash, make]
end

and Statement : sig
  type t =
    | FunctionDef of {
        location : Location.t;
        name : Identifier.t;
        args : Arguments.t;
        body : t list;
        decorator_list : Expression.t list;
        returns : Expression.t option;
        type_comment : string option;
        type_params : TypeParam.t list;
      }
    | AsyncFunctionDef of {
        location : Location.t;
        name : Identifier.t;
        args : Arguments.t;
        body : t list;
        decorator_list : Expression.t list;
        returns : Expression.t option;
        type_comment : string option;
        type_params : TypeParam.t list;
      }
    | ClassDef of {
        location : Location.t;
        name : Identifier.t;
        bases : Expression.t list;
        keywords : Keyword.t list;
        body : t list;
        decorator_list : Expression.t list;
        type_params : TypeParam.t list;
      }
    | Return of { location : Location.t; value : Expression.t option }
    | Delete of { location : Location.t; targets : Expression.t list }
    | Assign of {
        location : Location.t;
        targets : Expression.t list;
        value : Expression.t;
        type_comment : string option;
      }
    | TypeAlias of {
        location : Location.t;
        name : Expression.t;
        type_params : TypeParam.t list;
        value : Expression.t;
      }
    | AugAssign of {
        location : Location.t;
        target : Expression.t;
        op : BinaryOperator.t;
        value : Expression.t;
      }
    | AnnAssign of {
        location : Location.t;
        target : Expression.t;
        annotation : Expression.t;
        value : Expression.t option;
        simple : bool;
      }
    | For of {
        location : Location.t;
        target : Expression.t;
        iter : Expression.t;
        body : t list;
        orelse : t list;
        type_comment : string option;
      }
    | AsyncFor of {
        location : Location.t;
        target : Expression.t;
        iter : Expression.t;
        body : t list;
        orelse : t list;
        type_comment : string option;
      }
    | While of { location : Location.t; test : Expression.t; body : t list; orelse : t list }
    | If of { location : Location.t; test : Expression.t; body : t list; orelse : t list }
    | With of {
        location : Location.t;
        items : WithItem.t list;
        body : t list;
        type_comment : string option;
      }
    | AsyncWith of {
        location : Location.t;
        items : WithItem.t list;
        body : t list;
        type_comment : string option;
      }
    | Match of { location : Location.t; subject : Expression.t; cases : MatchCase.t list }
    | Raise of { location : Location.t; exc : Expression.t option; cause : Expression.t option }
    | Try of {
        location : Location.t;
        body : t list;
        handlers : ExceptionHandler.t list;
        orelse : t list;
        finalbody : t list;
      }
    | TryStar of {
        location : Location.t;
        body : t list;
        handlers : ExceptionHandler.t list;
        orelse : t list;
        finalbody : t list;
      }
    | Assert of { location : Location.t; test : Expression.t; msg : Expression.t option }
    | Import of { location : Location.t; names : ImportAlias.t list }
    | ImportFrom of {
        location : Location.t;
        module_ : Identifier.t option;
        names : ImportAlias.t list;
        level : int;
      }
    | Global of { location : Location.t; names : Identifier.t list }
    | Nonlocal of { location : Location.t; names : Identifier.t list }
    | Expr of { location : Location.t; value : Expression.t }
    | Pass of { location : Location.t }
    | Break of { location : Location.t }
    | Continue of { location : Location.t }
  [@@deriving sexp, compare, hash, make]
end = struct
  type t =
    | FunctionDef of {
        location : Location.t;
        name : Identifier.t;
        args : Arguments.t;
        body : t list;
        decorator_list : Expression.t list;
        returns : Expression.t option;
        type_comment : string option;
        type_params : TypeParam.t list;
      }
    | AsyncFunctionDef of {
        location : Location.t;
        name : Identifier.t;
        args : Arguments.t;
        body : t list;
        decorator_list : Expression.t list;
        returns : Expression.t option;
        type_comment : string option;
        type_params : TypeParam.t list;
      }
    | ClassDef of {
        location : Location.t;
        name : Identifier.t;
        bases : Expression.t list;
        keywords : Keyword.t list;
        body : t list;
        decorator_list : Expression.t list;
        type_params : TypeParam.t list;
      }
    | Return of { location : Location.t; value : Expression.t option }
    | Delete of { location : Location.t; targets : Expression.t list }
    | Assign of {
        location : Location.t;
        targets : Expression.t list;
        value : Expression.t;
        type_comment : string option;
      }
    | TypeAlias of {
        location : Location.t;
        name : Expression.t;
        type_params : TypeParam.t list;
        value : Expression.t;
      }
    | AugAssign of {
        location : Location.t;
        target : Expression.t;
        op : BinaryOperator.t;
        value : Expression.t;
      }
    | AnnAssign of {
        location : Location.t;
        target : Expression.t;
        annotation : Expression.t;
        value : Expression.t option;
        simple : bool;
      }
    | For of {
        location : Location.t;
        target : Expression.t;
        iter : Expression.t;
        body : t list;
        orelse : t list;
        type_comment : string option;
      }
    | AsyncFor of {
        location : Location.t;
        target : Expression.t;
        iter : Expression.t;
        body : t list;
        orelse : t list;
        type_comment : string option;
      }
    | While of { location : Location.t; test : Expression.t; body : t list; orelse : t list }
    | If of { location : Location.t; test : Expression.t; body : t list; orelse : t list }
    | With of {
        location : Location.t;
        items : WithItem.t list;
        body : t list;
        type_comment : string option;
      }
    | AsyncWith of {
        location : Location.t;
        items : WithItem.t list;
        body : t list;
        type_comment : string option;
      }
    | Match of { location : Location.t; subject : Expression.t; cases : MatchCase.t list }
    | Raise of { location : Location.t; exc : Expression.t option; cause : Expression.t option }
    | Try of {
        location : Location.t;
        body : t list;
        handlers : ExceptionHandler.t list;
        orelse : t list;
        finalbody : t list;
      }
    | TryStar of {
        location : Location.t;
        body : t list;
        handlers : ExceptionHandler.t list;
        orelse : t list;
        finalbody : t list;
      }
    | Assert of { location : Location.t; test : Expression.t; msg : Expression.t option }
    | Import of { location : Location.t; names : ImportAlias.t list }
    | ImportFrom of {
        location : Location.t;
        module_ : Identifier.t option;
        names : ImportAlias.t list;
        level : int;
      }
    | Global of { location : Location.t; names : Identifier.t list }
    | Nonlocal of { location : Location.t; names : Identifier.t list }
    | Expr of { location : Location.t; value : Expression.t }
    | Pass of { location : Location.t }
    | Break of { location : Location.t }
    | Continue of { location : Location.t }
  [@@deriving sexp, compare, hash, make]
end

module TypeIgnore = struct
  type t = { lineno : int; tag : string option } [@@deriving sexp, compare, hash, make]
end

module Module = struct
  type t = { body : Statement.t list; type_ignores : TypeIgnore.t list }
  [@@deriving sexp, compare, hash, make]
end

module FunctionType = struct
  type t = { argtypes : Expression.t list; returns : Expression.t }
  [@@deriving sexp, compare, hash, make]
end

module MakeTaglessFinal = struct
  let argument ~location ~identifier ~annotation ~type_comment =
    Argument.make ~location ~identifier ?annotation ?type_comment ()

  let arguments ~posonlyargs ~args ~vararg ~kwonlyargs ~kw_defaults ~kwarg ~defaults =
    Arguments.make ~posonlyargs ~args ?vararg ~kwonlyargs ~kw_defaults ?kwarg ~defaults ()

  let binary_operator =
    let open BinaryOperator in
    TaglessFinal.BinaryOperator.make ~add:(make_add ()) ~sub:(make_sub ())
      ~mult:(make_mult ()) ~matmult:(make_matmult ()) ~div:(make_div ())
      ~mod_:(make_mod ()) ~pow:(make_pow ()) ~lshift:(make_lshift ())
      ~rshift:(make_rshift ()) ~bitor:(make_bitor ()) ~bitxor:(make_bitxor ())
      ~bitand:(make_bitand ()) ~floordiv:(make_floordiv ()) ()

  let boolean_operator =
    let open BooleanOperator in
    TaglessFinal.BooleanOperator.make ~and_:(make_and ()) ~or_:(make_or ()) ()

  let comparison_operator =
    let open ComparisonOperator in
    TaglessFinal.ComparisonOperator.make ~eq:(make_eq ()) ~noteq:(make_noteq ())
      ~lt:(make_lt ()) ~lte:(make_lte ()) ~gt:(make_gt ()) ~gte:(make_gte ())
      ~is:(make_is ()) ~isnot:(make_isnot ()) ~in_:(make_in ())
      ~notin:(make_notin ()) ()

  let comprehension ~target ~iter ~ifs ~is_async =
    Comprehension.make ~target ~iter ~ifs ~is_async ()

  let constant =
    let open Constant in
    TaglessFinal.Constant.make ~none:(make_none ()) ~false_:(make_false ())
      ~true_:(make_true ()) ~ellipsis:(make_ellipsis ()) ~integer:make_integer
      ~big_integer:make_big_integer ~float_:make_float ~complex:make_complex
      ~string_:make_string ~byte_string:make_byte_string ()

  let exception_handler ~location ~type_ ~name ~body =
    ExceptionHandler.make ~location ?type_ ?name ~body ()

  let expression =
    let open Expression in
    TaglessFinal.Expression.make
      ~bool_op:(fun ~location ~op ~values -> make_boolop ~location ~op ~values ())
      ~named_expr:(fun ~location ~target ~value -> make_namedexpr ~location ~target ~value ())
      ~bin_op:(fun ~location ~left ~op ~right -> make_binop ~location ~left ~op ~right ())
      ~unary_op:(fun ~location ~op ~operand -> make_unaryop ~location ~op ~operand ())
      ~lambda:(fun ~location ~args ~body -> make_lambda ~location ~args ~body ())
      ~if_exp:(fun ~location ~test ~body ~orelse ->
        make_ifexp ~location ~test ~body ~orelse ())
      ~dict:(fun ~location ~keys ~values -> make_dict ~location ~keys ~values ())
      ~set:(fun ~location ~elts -> make_set ~location ~elts ())
      ~list_comp:(fun ~location ~elt ~generators ->
        make_listcomp ~location ~elt ~generators ())
      ~set_comp:(fun ~location ~elt ~generators -> make_setcomp ~location ~elt ~generators ())
      ~dict_comp:(fun ~location ~key ~value ~generators ->
        make_dictcomp ~location ~key ~value ~generators ())
      ~generator_exp:(fun ~location ~elt ~generators ->
        make_generatorexp ~location ~elt ~generators ())
      ~await:(fun ~location ~value -> make_await ~location ~value ())
      ~yield:(fun ~location ~value -> make_yield ~location ?value ())
      ~yield_from:(fun ~location ~value -> make_yieldfrom ~location ~value ())
      ~compare:(fun ~location ~left ~ops ~comparators ->
        make_compare ~location ~left ~ops ~comparators ())
      ~call:(fun ~location ~func ~args ~keywords ->
        make_call ~location ~func ~args ~keywords ())
      ~formatted_value:(fun ~location ~value ~conversion ~format_spec ->
        make_formattedvalue ~location ~value ~conversion ?format_spec ())
      ~joined_str:(fun ~location ~values -> make_joinedstr ~location ~values ())
      ~constant:(fun ~location ~value ~kind -> make_constant ~location ~value ?kind ())
      ~attribute:(fun ~location ~value ~attr ~ctx ->
        make_attribute ~location ~value ~attr ~ctx ())
      ~subscript:(fun ~location ~value ~slice ~ctx ->
        make_subscript ~location ~value ~slice ~ctx ())
      ~starred:(fun ~location ~value ~ctx -> make_starred ~location ~value ~ctx ())
      ~name:(fun ~location ~id ~ctx -> make_name ~location ~id ~ctx ())
      ~list:(fun ~location ~elts ~ctx -> make_list ~location ~elts ~ctx ())
      ~tuple:(fun ~location ~elts ~ctx -> make_tuple ~location ~elts ~ctx ())
      ~slice:(fun ~location ~lower ~upper ~step -> make_slice ~location ?lower ?upper ?step ())
      ()

  let expression_context =
    let open ExpressionContext in
    TaglessFinal.ExpressionContext.make ~load:(make_load ()) ~store:(make_store ())
      ~del:(make_del ()) ()

  let identifier id = Identifier.make id ()
  let import_alias ~location ~name ~asname = ImportAlias.make ~location ~name ?asname ()
  let keyword ~location ~arg ~value = Keyword.make ~location ?arg ~value ()
  let location ~start ~stop = Location.make ~start ~stop ()
  let match_case ~pattern ~guard ~body = MatchCase.make ~pattern ?guard ~body ()
  let module_ ~body ~type_ignores = Module.make ~body ~type_ignores ()
  let function_type ~argtypes ~returns = FunctionType.make ~argtypes ~returns ()

  let type_param =
    let open TypeParam in
    TaglessFinal.TypeParam.make
      ~type_var:(fun ~location ~name ~bound -> make_typevar ~location ~name ?bound ())
      ~param_spec:(fun ~location ~name -> make_paramspec ~location ~name ())
      ~type_var_tuple:(fun ~location ~name -> make_typevartuple ~location ~name ())
      ()

  let pattern =
    let open Pattern in
    TaglessFinal.Pattern.make
      ~match_value:(fun ~location ~value -> make_matchvalue ~location ~value ())
      ~match_singleton:(fun ~location ~value -> make_matchsingleton ~location ~value ())
      ~match_sequence:(fun ~location ~patterns -> make_matchsequence ~location ~patterns ())
      ~match_mapping:(fun ~location ~keys ~patterns ~rest ->
        make_matchmapping ~location ~keys ~patterns ?rest ())
      ~match_class:(fun ~location ~cls ~patterns ~kwd_attrs ~kwd_patterns ->
        make_matchclass ~location ~cls ~patterns ~kwd_attrs ~kwd_patterns ())
      ~match_star:(fun ~location ~name -> make_matchstar ~location ?name ())
      ~match_as:(fun ~location ~pattern ~name -> make_matchas ~location ?pattern ?name ())
      ~match_or:(fun ~location ~patterns -> make_matchor ~location ~patterns ())
      ()

  let position ~line ~column = Position.make ~line ~column ()

  let statement =
    let open Statement in
    TaglessFinal.Statement.make
      ~function_def:(fun
          ~location ~name ~args ~body ~decorator_list ~returns ~type_comment ~type_params ->
        make_functiondef ~location ~name ~args ~body ~decorator_list ?returns ?type_comment
          ~type_params ())
      ~async_function_def:(fun
          ~location ~name ~args ~body ~decorator_list ~returns ~type_comment ~type_params ->
        make_asyncfunctiondef ~location ~name ~args ~body ~decorator_list ?returns
          ?type_comment ~type_params ())
      ~class_def:(fun ~location ~name ~bases ~keywords ~body ~decorator_list ~type_params ->
        make_classdef ~location ~name ~bases ~keywords ~body ~decorator_list ~type_params ())
      ~return:(fun ~location ~value -> make_return ~location ?value ())
      ~delete:(fun ~location ~targets -> make_delete ~location ~targets ())
      ~assign:(fun ~location ~targets ~value ~type_comment ->
        make_assign ~location ~targets ~value ?type_comment ())
      ~type_alias:(fun ~location ~name ~type_params ~value ->
        make_typealias ~location ~name ~type_params ~value ())
      ~aug_assign:(fun ~location ~target ~op ~value ->
        make_augassign ~location ~target ~op ~value ())
      ~ann_assign:(fun ~location ~target ~annotation ~value ~simple ->
        make_annassign ~location ~target ~annotation ?value ~simple ())
      ~for_:(fun ~location ~target ~iter ~body ~orelse ~type_comment ->
        make_for ~location ~target ~iter ~body ~orelse ?type_comment ())
      ~async_for:(fun ~location ~target ~iter ~body ~orelse ~type_comment ->
        make_asyncfor ~location ~target ~iter ~body ~orelse ?type_comment ())
      ~while_:(fun ~location ~test ~body ~orelse ->
        make_while ~location ~test ~body ~orelse ())
      ~if_:(fun ~location ~test ~body ~orelse -> make_if ~location ~test ~body ~orelse ())
      ~with_:(fun ~location ~items ~body ~type_comment ->
        make_with ~location ~items ~body ?type_comment ())
      ~async_with:(fun ~location ~items ~body ~type_comment ->
        make_asyncwith ~location ~items ~body ?type_comment ())
      ~match_:(fun ~location ~subject ~cases -> make_match ~location ~subject ~cases ())
      ~raise_:(fun ~location ~exc ~cause -> make_raise ~location ?exc ?cause ())
      ~try_:(fun ~location ~body ~handlers ~orelse ~finalbody ->
        make_try ~location ~body ~handlers ~orelse ~finalbody ())
      ~try_star:(fun ~location ~body ~handlers ~orelse ~finalbody ->
        make_trystar ~location ~body ~handlers ~orelse ~finalbody ())
      ~assert_:(fun ~location ~test ~msg -> make_assert ~location ~test ?msg ())
      ~import:(fun ~location ~names -> make_import ~location ~names ())
      ~import_from:(fun ~location ~module_ ~names ~level ->
        make_importfrom ~location ?module_ ~names ~level ())
      ~global:(fun ~location ~names -> make_global ~location ~names ())
      ~nonlocal:(fun ~location ~names -> make_nonlocal ~location ~names ())
      ~expr:(fun ~location ~value -> make_expr ~location ~value ())
      ~pass:(fun ~location -> make_pass ~location ())
      ~break:(fun ~location -> make_break ~location ())
      ~continue:(fun ~location -> make_continue ~location ())
      ()

  let type_ignore ~lineno ~tag = TypeIgnore.make ~lineno ~tag ()

  let unary_operator =
    let open UnaryOperator in
    TaglessFinal.UnaryOperator.make ~invert:(make_invert ()) ~not_:(make_not ())
      ~uadd:(make_uadd ()) ~usub:(make_usub ()) ()

  let with_item ~context_expr ~optional_vars = WithItem.make ~context_expr ?optional_vars ()
end

let make_tagless_final =
  let open MakeTaglessFinal in
  TaglessFinal.make ~argument ~arguments ~binary_operator ~boolean_operator ~comparison_operator
    ~comprehension ~constant ~exception_handler ~expression ~expression_context ~function_type
    ~identifier ~import_alias ~keyword ~location ~match_case ~module_ ~pattern ~position ~statement
    ~type_ignore ~type_param ~unary_operator ~with_item
