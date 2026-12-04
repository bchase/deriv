import gleam/bool
import bchase/io
import gleam/set
import gleam/pair
import gleam/option.{type Option, Some, None}
import gleam/dict.{type Dict}
import gleam/result
import gleam/list
import gleam/string
import gleam/regexp.{Match} as re
import glance.{type CustomType, type TypeAlias} as g
import deriv/internal/types.{type Derivation, Derivation, DerivField, type DerivFieldOpt, DerivFieldOpt, type DerivFieldOpts}
import deriv/gen/types.{type GleamFile, type Gen1, Gen1, type AST, type GleamPath, type CustomTypeVariantLabelledField, type Opts, type TypeDef, type Def, Def, Opts, CustomTypeVariantLabelledField, parse_gleam_module_path} as gen
import deriv/internal/glance.{z} as dg
import nibble
import nibble/lexer

pub fn suppress_option_warnings() -> List(Option(Nil)) { [None, Some(Nil)] }

pub fn parse_type_with_derivations(type_: CustomType, src: String) -> Result(#(CustomType, List(Derivation), DerivFieldOpts), Nil) {
  let assert Ok(type_line_re) =
    // { "^(pub )?type\\s+?" <> type_.name <> "([(]|\\s|[{])" }
    { "^(pub\\s+(opaque\\s+)?)?type\\s+?" <> type_.name <> "([(]|\\s|[{])" }
    |> re.compile(re.Options(case_insensitive: False, multi_line: True))

  case re.check(type_line_re, src) {
    False -> Error(Nil)
    True -> {
      let lines_from_type_start_to_eof =
        src
        |> string.split("\n")
        |> list.drop_while(fn(line) {
          !re.check(type_line_re, line)
        })

      case lines_from_type_start_to_eof {
        [] -> // NOTE: this case runs for types without variants, e.g. `type Foo\n`
          Error(Nil)

        _ -> {
          let lines_from_type_start_except_last =
            lines_from_type_start_to_eof
            |> list.take_while(fn(line) {
              !string.starts_with(line, "}")
            })

          let assert Ok(line_last_for_type) =
            lines_from_type_start_to_eof
            |> list.drop(list.length(lines_from_type_start_except_last))
            |> list.take(1)
            |> list.first

          let lines =
            [
              lines_from_type_start_except_last,
              [line_last_for_type],
            ]
            |> list.flatten

          case parse_derivations_from_inside_type_def_lines(lines) {
            #(derivs, opts) -> {
              let type_opts =
                opts
                |> list.map(fn(opt) { #(DerivField(type_: type_.name, variant: "", field: ""), [opt]) })
                |> dict.from_list

              let deriv_field_opts =
                lines
                |> parse_all_deriv_field_opts
                |> dict.merge(type_opts)

              Ok(#(type_, derivs, deriv_field_opts))
            }
          }
        }
      }
    }
  }
}

fn type_alias_src_from(
  lines: List(String),
) -> Result(#(TypeAlias, String), Nil) {
  lines
  |> list.fold_until(#(Error(Nil), ""), fn(acc, line) {
    let #(_result, src) = acc
    let src = string.join([src, line], "\n")

    {
      use module <- result.try(g.module(src) |> result.replace_error(Nil))
      use type_alias <- result.try(module.type_aliases |> list.first())

      Ok(list.Stop(#(Ok(#(type_alias.definition, src)), src)))
    }
    |> result.unwrap(list.Continue(#(Error(Nil), src)))
  })
  |> pair.first
}

fn type_alias_and_derivs_from(
  lines: List(String),
) -> Result(#(TypeAlias, List(Derivation), DerivFieldOpts), Nil) {
  use #(type_alias, src) <- result.try(type_alias_src_from(lines))

  let #(derivs, _opts) = parse_derivations_from_inside_type_def_lines(string.split(src, "\n"))

  Ok(#(type_alias, derivs, dict.new()))
}

pub fn parse_type_aliases_with_derivations(type_: TypeAlias, src: String) -> Result(#(TypeAlias, List(Derivation), DerivFieldOpts), Nil) {
  let assert Ok(type_line_re) = re.compile("^(pub )?type\\s+?" <> type_.name <> "([(]|\\s|[=])", re.Options(case_insensitive: False, multi_line: True))

  case re.check(type_line_re, src) {
    False -> Error(Nil)
    True -> {
      let lines_from_type_alias_start_to_eof =
        src
        |> string.split("\n")
        |> list.drop_while(fn(line) {
          !re.check(type_line_re, line)
        })

      type_alias_and_derivs_from(lines_from_type_alias_start_to_eof)
    }
  }
}

fn parse_derivations_from_inside_type_def_lines(
  lines: List(String),
) -> #(List(Derivation), List(DerivFieldOpt)) {
  let derivs =
    lines
    |> list.map(fn(line) {
      case string.split(line, "//$") {
        [_, mc] ->
          parse_derivations(mc)
          |> result.unwrap([])

        _ ->
          []
      }
    })
    |> list.flatten
    |> list.reverse

  let opts =
    lines
    |> list.map(fn(line) {
      case string.split(line, "//$") {
        [_, mc] ->
          parse_type_opts(mc)
          |> result.unwrap([])

        _ ->
          []
      }
    })
    |> list.flatten
    |> list.reverse

  #(derivs, opts)
}

pub fn parse_import_with_derivations(import_: g.Import, src: String) -> Result(#(g.Import, List(Derivation)), Nil) {
  let magic_comment =
    src
    |> string.split("\n")
    |> list.find(fn(line) {
      string.starts_with(line, "import ") &&
        string.contains(line, import_.module)
    })
    |> result.map(string.split(_, "//$"))

  case magic_comment {
    Ok([_, mc]) ->
      parse_derivations(mc)
      |> result.map(fn(ds) {
        #(import_, ds)
      })

    _ -> Error(Nil)
  }
}

fn parse_derivations(
  raw: String,
) -> Result(List(Derivation), Nil) {
  raw
  |> string.trim
  |> string.split(" ")
  |> fn(tokens) {
    case tokens {
      ["derive", name, ..opts] ->
        Ok([Derivation(name:, opts:)])

      _ ->
        Error(Nil)
    }
  }
}

fn parse_type_opts(
  raw: String,
) -> Result(List(DerivFieldOpt), Nil) {
  raw
  |> string.trim
  |> string.split(" ")
  |> fn(tokens) {
    case tokens {
      ["derive", ..] ->
        Error(Nil)

      [_, ..] as strs ->
        Ok([DerivFieldOpt(raw:, strs:)])

      _ ->
        Error(Nil)
    }
  }
}

type DerivFieldOptsAcc {
  DerivFieldOptsAcc(
    type_: Result(String, Nil),
    variant: Result(String, Nil),
    field: Result(String, Nil),
    opts: DerivFieldOpts,
  )
}

fn parse_all_deriv_field_opts(lines: List(String)) -> DerivFieldOpts {
  let assert Ok(type_re) =
    "^\\s*(pub\\s+)?type\\s+([A-Z]\\w*)(\\s*|[(])"
    |> re.from_string

  let assert Ok(variant_re) =
    "^\\s*([A-Z]\\w*)\\s*[(]?"
    |> re.from_string

  let assert Ok(field_re) =
    "^\\s*([a-z]\\w*)\\s*[:]"
    |> re.from_string

  lines
  |> list.fold(DerivFieldOptsAcc(Error(Nil), Error(Nil), Error(Nil), dict.new()), fn(acc, line) {
    let type_ =
      case re.scan(type_re, line) {
        [Match(_txt, [_, Some(type_), ..])] -> Ok(type_)
        _ -> Error(Nil)
      }

    let variant =
      case re.scan(variant_re, line) {
        [Match(_txt, [Some(variant)])] -> Ok(variant)
        _ -> Error(Nil)
      }

    let field =
      case re.scan(field_re, line) {
        [Match(_txt, [Some(field)])] -> Ok(field)
        _ -> Error(Nil)
      }

    let acc =
      case type_ {
        Ok(_) -> DerivFieldOptsAcc(..acc, type_:)
        _ -> acc
      }

    let acc =
      case variant {
        Ok(_) -> DerivFieldOptsAcc(..acc, variant:)
        _ -> acc
      }

    let acc =
      case field {
        Ok(_) -> DerivFieldOptsAcc(..acc, field:)
        _ -> acc
      }

    case acc.type_, acc.variant {
      Ok(type_), Ok(variant) -> {
        case parse_deriv_field_opts(line) {
          [] -> acc
          new_opts -> {
            let field =
              case acc.field {
                Ok(field) ->
                  field

                Error(Nil) ->
                  ""
              }

            let key = DerivField(type_:, variant:, field:)

            let opts =
              acc.opts
              |> dict.upsert(key, fn(opts) {
                opts
                |> option.unwrap([])
                |> list.append(new_opts)
              })

            DerivFieldOptsAcc(..acc, opts:)
          }
        }
      }

      _, _ -> acc
    }
  })
  |> fn(acc) {
    acc.opts
  }
}

fn parse_deriv_field_opts(str: String) -> List(DerivFieldOpt) {
  let assert Ok(magic_comment_re) = re.from_string("\\s*[/][/][$]\\s*")
  let assert Ok(whitespace_re) = re.from_string("\\s+")

  case re.split(magic_comment_re, str) {
    [_, magic_comment] ->
      case re.split(whitespace_re, magic_comment) {
        [] -> []
        strs -> [DerivFieldOpt(strs:, raw: magic_comment)]
      }

    _ ->
      []
  }
}

//

type Token {
  Bare(String)
  Colon
  Str(String)
  //
  NonKeyVal(String)
}

fn lexer() -> lexer.Lexer(Token, Nil) {
  lexer.simple([
    lexer.token(":", Colon),

    lexer.identifier("[a-zA-Z]", "[-_a-zA-Z0-9./]", set.new(), Bare),
    lexer.string("\"", Str),

    lexer.identifier("[^:\"\\s]", "[^:\\s]", set.new(), NonKeyVal),

    lexer.whitespace(Nil) |> lexer.ignore,
  ])
}

fn parser() {
  nibble.one_of([
    key_val_parser(),
    non_key_val_parser(),
  ])
}

fn non_key_val_parser() {
  use str <- nibble.do(nibble.take_map("non key val", fn(t) {
    case t {
      NonKeyVal(key) -> Some(key)
      _ -> None
    }
  }))

  nibble.return(Error(str))
}

fn key_val_parser() {
  use key <- nibble.do(nibble.take_map("key bare", fn(t) {
    case t {
      Bare(key) -> Some(key)
      _ -> None
    }
  }))

  nibble.one_of([
    {
      use _<- nibble.do(nibble.token(Colon))

      use val <- nibble.do(
        nibble.one_of([
          nibble.take_map("val str", fn(t) {
            case t {
              Str(val) -> Some(val)
              _ -> None
            }
          }),
          nibble.take_map("val bare", fn(t) {
            case t {
              Bare(val) -> Some(val)
              _ -> None
            }
          }),
        ])
      )

      nibble.return(Ok(#(key, val)))
    },

    nibble.return(Error(key))
  ])
}

pub fn parse_args(
  raw raw: String,
) -> gen.Args {
  let #(rest, named) = parse_named_params(str: raw)
  gen.Args(raw:, named:, rest:)
}

pub fn parse_named_params(
  str str: String,
) -> #(List(String), Dict(String, String)) {
  {
    use tokens <- result.try(str |> lexer.run(lexer()) |> result.replace_error(Nil))
    use pairs <- result.try(nibble.run(tokens, nibble.many(parser())) |> result.replace_error(Nil))
    let #(pairs, rest) = result.partition(pairs)
    let rest = list.reverse(rest)
    Ok(#(rest, dict.from_list(pairs)))
  }
  |> result.unwrap(#([], dict.new()))
}

//

type Gen = #(#(GleamPath, Option(String)), Opts)

pub fn parse_type_gens(
  type_ type_: g.CustomType,
  src src: String,
  ast ast: AST,
  parse parse: fn(String) -> Result(GleamPath, String),
) -> Result(TypeGens, Nil) {
  use raw <- result.try(parse_raw_type_gens(type_:, src:, ast:))
  Ok(from_raw(raw, type_, parse))
}

fn parse_custom_type_variant_labelled_field_derives(
  raw raw: RawTypeGens,
  type_ custom_type: g.CustomType,
  parse parse: fn(String) -> Result(GleamPath, String),
// ) -> List(#(CustomTypeVariantLabelledField, Gen1)) {
) -> Dict(CustomTypeVariantLabelledField, List(Gen1)) {
  let assert Ok(derive_re) =
    "^([/\\w]+)[.](\\w+)(\\s+(.+))?$"
    |> re.from_string

  raw.opts
  |> dict.to_list
  |> list.flat_map(fn(opt) {
    case opt {
      #(#(variant, field_name), opts) -> {
        opts
        |> list.filter_map(fn(opt) {
          let default_opts = None

          case default_opts, re.scan(derive_re, opt) {
            opts, [re.Match(_, [Some(module_path), Some(func)])] |
            _, [re.Match(_, [Some(module_path), Some(func), _, opts])] -> {
              use module_path <- result.try({
                parse(module_path) |> result.map_error(fn(_err) { Nil }) // TODO
              })

              use field_name <- result.try({
                option.to_result(field_name, Nil)
              })

              use variant <- result.try({
                custom_type.variants
                |> list.find(fn(v) { v.name == variant })
              })

              use #(field_idx, field_type) <- result.try({
                variant.fields
                |> list.index_map(pair.new)
                |> list.find_map(fn(x) {
                  let #(field, idx) = x

                  case field {
                    g.LabelledVariantField(item: type_, label:) if label == field_name  ->
                      Ok(#(idx, type_))

                    g.LabelledVariantField(..) |
                    g.UnlabelledVariantField(..) ->
                      Error(Nil)
                  }
                })
              })

              let gen = Gen1(module_path:, func:, opts: opts |> option.unwrap("") |> Opts)

              let field = CustomTypeVariantLabelledField(
                custom_type:,
                variant:,
                field_idx:,
                field_name:,
                field_type:,
              )

              Ok(#(field, gen))
            }

            _, _ ->
              Error(Nil)
          }
        })
      }
    }
  })
  |> list.group(pair.first)
  |> dict.map_values(fn(_, xs) { xs |> list.map(pair.second) })
}

pub fn parse_raw_type_gens(
  type_ type_: g.CustomType,
  src src: String,
  ast ast: AST
) -> Result(RawTypeGens, Nil) {
  use g.Definition(_, ct) <- result.try(dict.get(ast.custom_types, type_.name))

  use src <- result.try(dg.read_span(src:, span: ct.location))

  use rest <- result.try(src |> string.split("{") |> list.rest)

  let lines =
    rest
    |> string.join("{")
    |> string.split("\n")
    |> list.map(string.trim)

  Ok(parse_type_gens_(lines:))
}

pub type RawTypeGens {
  RawTypeGens(
    gens: List(String),
    opts: Dict(#(String, Option(String)), List(String)),
  )
}

pub type TypeGens {
  TypeGens(
    gens: List(#(#(GleamPath, String), String)),
    opts: Dict(#(String, Option(String), String), List(String)),
    fields: Dict(CustomTypeVariantLabelledField, List(Gen1))
  )
}

pub type FieldGens {
  FieldsGens(
    field: CustomTypeVariantLabelledField,
    gens: List(#(#(GleamPath, String), String)),
  )
}

pub fn from_raw(
  gen gen: RawTypeGens,
  type_ type_: g.CustomType,
  parse parse: fn(String) -> Result(GleamPath, String),
) -> TypeGens {
  let #(gens, type_opts) =
    gen.gens
    |> list.map(fn(str) {
      let #(first_str, rest_str) =
        case string.split(str, " ") {
          [] -> #(str, "")
          [str, ..rest] -> #(str, rest |> string.join(" ") |> string.trim)
        }

      case string.split(first_str, ".") {
        [] | [_] | [_, _, _, ..] -> {
          // io.log_err([
          //   "failed to parse type gen:",
          //   string.inspect(gen),
          // ])
          Error(#(first_str, rest_str))
        }

        [str, func] ->
          case parse(str) {
            Error(_err) -> {
              // io.log_err([
              //   "failed to parse type gen gleam module path:",
              //   err,
              // ])
              Error(#(first_str, rest_str))
            }

            Ok(path) -> {
              let gen = #(#(path, func), rest_str)
              Ok(gen)
            }
          }
      }
    })
    |> result.partition

  let field_opts =
    gen.opts
    |> dict.to_list
    |> list.flat_map(fn(t) {
      let #(#(var, field), strs) = t

      strs
      |> list.map(fn(str) {
        let #(key, val) =
          case string.split(str, " ") {
            [] -> #(str, "")
            [key, ..rest] -> #(key, rest |> string.join(" "))
          }

        #(#(var, field, key), val)
      })
    })

  let type_opts =
    type_opts
    |> list.map(fn(x) {
      let #(key, val) = x
      #(#(type_.name, None, key), val)
    })

  let opts =
    field_opts
    |> list.append(type_opts)
    |> list.group(pair.first)
    |> dict.map_values(fn(_key, vals) {
      list.map(vals, pair.second)
    })

  let fields =
    parse_custom_type_variant_labelled_field_derives(raw: gen, type_:, parse:)

  TypeGens(gens:, opts:, fields:)
}

type Match {
  MagicComment
  Variant
  Field
}

fn parse_type_gens_(
  lines lines: List(String),
) -> RawTypeGens {
  let assert Ok(magic_comment_re) =
    "^[/][/][$]\\s*(.+)" |> re.from_string

  let magic_comment = fn(str) {
    case re.scan(magic_comment_re, str) {
      [re.Match(_, submatches: [Some(str)])] -> Ok(#(MagicComment, str))
      _ -> Error(Nil)
    }
  }

  let assert Ok(variant_re) =
    "^([A-Z][A-Za-z0-9]+)" |> re.from_string

  let variant = fn(str) {
    case re.scan(variant_re, str) {
      [re.Match(_, submatches: [Some(str)])] -> Ok(#(Variant, str))
      _ -> Error(Nil)
    }
  }

  let assert Ok(field_re) =
    "^([a-z][_a-z0-9]+)" |> re.from_string

  let field = fn(str) {
    case re.scan(field_re, str) {
      [re.Match(_, submatches: [Some(str)])] -> Ok(#(Field, str))
      _ -> Error(Nil)
    }
  }

  let scan = fn(str) {
    [
      magic_comment,
      variant,
      field
    ]
    |> list.find_map(fn(f) { f(str) })
  }

  let opts: List(#(String, Option(String), String)) = []

  list.fold(lines, #(None, None, [], opts), fn(acc, line) {
    let #(var, field, gens, opts) = acc

    case scan(line) {
      Error(Nil) ->
        acc

      Ok(#(MagicComment, str)) ->
        case var {
          None ->
            #(var, field, gens |> list.append([str]), opts)

          Some(var) ->
            #(Some(var), field, gens, opts |> list.append([#(var, field, str)]))
        }

      Ok(#(Variant, var)) ->
        #(Some(var), None, gens, opts)

      Ok(#(Field, field)) ->
        #(var, Some(field), gens, opts)
    }
  })
  |> fn(acc) {
    let #(_var, _field, gens, opts) = acc

    let opts =
      opts
      |> list.group(fn(t) {
        let #(var, field, _str) = t
        #(var, field)
      })
      |> dict.map_values(fn(_, vals) {
        list.map(vals, fn(val) {
          let #(_var, _field, str) = val
          str
        })
      })

    RawTypeGens(gens:, opts:)
  }
}

// TODO mv non-parsing logic

fn starts_with(
  str str: String,
  ch_to_ch f: fn(String) -> String
) -> Bool {
  str
  |> string.first
  |> result.map(fn(ch) { f(ch) == ch })
  |> result.unwrap(False)
}

fn starts_with_lowercase(
  str str: String,
) -> Bool {
  str |> starts_with(string.lowercase)
}

fn starts_with_uppercase(
  str str: String,
) -> Bool {
  str |> starts_with(string.uppercase)
}

pub type Ident {
  Ident(
    module: GleamPath,
    rest: List(String),
  )
}

pub type Ref {
  FunctionRef(def: Def(g.Function))
  CustomTypeRef(
    def: Def(g.CustomType),
    variant: Option(String),
    field: Option(String),
  )
}

pub fn find_variant(
  def def: Def(g.CustomType),
  variant variant: String,
) -> Result(g.Variant, String) {
  def.def.definition.variants
  |> list.find(fn(v) { v.name == variant })
  |> result.replace_error("Variant not found: " <> variant <> " " <> string.inspect(def))
}

pub fn find_field(
  def def: Def(g.CustomType),
  variant variant: Option(String),
  field field: String,
) -> Result(g.Type, String) {
    case variant {
      Some(variant) -> find_field_in_variant(def:, variant:, field:)
      None -> find_field_in_all_variants(def:, field:)
    }
}

fn find_field_in_variant(
  def def: Def(g.CustomType),
  variant variant: String,
  field field: String,
) -> Result(g.Type, String) {
  use variant <- result.try(find_variant(def:, variant:))

  variant.fields
  |> list.find_map(fn(f) {
    case f {
      g.LabelledVariantField(label:, item: type_) if label == field -> Ok(type_)
      _ -> Error(Nil)
    }
  })
  |> result.replace_error("Field not found: " <> string.inspect(#(variant, field)) <> " " <> string.inspect(def))
}

fn find_field_in_all_variants(
  def def: Def(g.CustomType),
  field field: String,
) -> Result(g.Type, String) {
  let field_types =
    def.def.definition.variants
    |> list.filter_map(fn(variant) {
      variant.fields
      |> list.find_map(fn(f) {
        case f {
          g.LabelledVariantField(item: type_, label:) if label == field -> Ok(type_)
          _ -> Error(Nil)
        }
      })
    })

  use field_type <- result.try(
    list.first(field_types)
    |> result.replace_error("Field not found: " <> field <> " " <> string.inspect(def))
  )

  use <- bool.guard(list.length(field_types) != list.length(def.def.definition.variants), {
    Error("Variants must all include field: " <> field <> " " <> string.inspect(def))
  })

  case field_types |> list.all(fn(t) { t == field_type }) {
    True -> Ok(field_type)
    False -> Error("Field types differ b/w variants: " <> field <> " " <> string.inspect(def))
  }
}

fn type_def_to_def(
  type_def td: TypeDef,
) -> Def(g.CustomType) {
  Def(path: td.path, def: td.def, qualified: td.qualified)
}

pub fn resolve_ident(
  ident ident: Ident,
  ctx ctx: gen.Context,
  get_custom_type get_custom_type: fn(Option(String), String) -> Result(TypeDef, String),
  get_function get_function: fn(Option(String), String) -> Result(Def(g.Function), String),
) -> Result(Ref, String) {
  let module = {
    use <- bool.guard(ident.module == ctx.file.path, None)
    Some(ident.module.module)
  }

  case ident.rest {
    [func_or_type] ->
      case starts_with_lowercase(func_or_type), starts_with_uppercase(func_or_type) {
        True, _ ->
          get_function(module, func_or_type)
          |> result.map(FunctionRef)

        _, True ->
          get_custom_type(module, func_or_type)
          |> result.map(fn(def) {
            CustomTypeRef(def: type_def_to_def(def), variant: None, field: None)
          })

        False, False ->
          Error("Invalid func or type name: " <> string.inspect(ident))
      }

    [type_, field_or_variant] -> {
      use def <- result.try(get_custom_type(module, type_))
      let def = type_def_to_def(def)
      case starts_with_lowercase(field_or_variant), starts_with_uppercase(field_or_variant) {
        True, _ ->
          Ok(CustomTypeRef(def:, variant: None, field: Some(field_or_variant)))

        _, True ->
          Ok(CustomTypeRef(def:, variant: Some(field_or_variant), field: None))

        False, False ->
          Error("Invalid field or variant name: " <> string.inspect(ident))
      }
    }

    [type_, variant, field] -> {
      use def <- result.try(get_custom_type(module, type_))
      let def = type_def_to_def(def)
      Ok(CustomTypeRef(def:, variant: Some(variant), field: Some(field)))
    }

    _ ->
      Error("Invalid ident: " <> string.inspect(ident))

  }
}

pub fn ident_re() -> re.Regexp {
  let assert Ok(re) = "[./\\w]+" |> re.from_string
  re
}

// TODO dup probably
pub fn parse_ident(
  str str: String,
  file file: GleamFile,
) -> Result(Ident, String) {
  let err = "Bad ident: " <> str <> " | file: " <> file.filepath

  use raw <- result.try({
    let ident_re = ident_re()

    re.scan(ident_re, str)
    |> list.first
    |> result.map(fn(m) { m.content })
    |> result.replace_error("Invalid ident: " <> str)
  })

  case string.split(raw, ".") {
    [type_or_func] ->
      Ok(Ident(module: file.path, rest: [type_or_func]))

    [module, ..rest] ->
      module
      |> parse_gleam_module_path
      |> result.replace_error("`parse_ident` bad gleam module path: " <> module)
      |> result.map(Ident(module: _, rest:))

    _ ->
      Error(err)
  }
  |> result.try(fn(ident) {
    let assert Ok(re) = "\\w+" |> re.from_string
    use <- bool.guard(!list.all(ident.rest, re.check(re, _)), Error(err))
    Ok(ident)
  })
}

pub type TopLevelCall {
  TopLevelCall(
    subject: Ref,
    call: #(GleamPath, String),
    opts: String,
  )
}

pub fn top_level_type_gens(
  ctx ctx: gen.Context,
  //
  get_custom_type get_custom_type: fn(Option(String), String) -> Result(TypeDef, String),
  get_function get_function: fn(Option(String), String) -> Result(Def(g.Function), String),
) -> Result(List(#(g.Definition(g.CustomType), TypeGens)), String) {
  let tl = parse_top_level(ctx:, get_custom_type:, get_function:)

  tl.calls
  |> list.group(fn(call) { call.subject })
  |> dict.map_values(fn(subject, calls) {
    let #(def, variant, field) =
      case subject {
        FunctionRef(..) -> panic as "top-level func gen currently unsupported"
        CustomTypeRef(def:, variant:, field:) -> #(def, variant, field)
      }

    {
      use #(gens, fields) <- result.try({
        case variant, field {
          Some(_variant), None |
          None, Some(_field) ->
            panic as { "`top_level_type_gens` variant or field only: " <> string.inspect(subject) }

          Some(variant), Some(field) -> {
            let custom_type = def.def.definition

            use variant <- result.try({
              custom_type.variants
              |> list.find(fn(v) { v.name == variant })
            })

            use #(field_idx, field_name, field_type) <- result.try({
              variant.fields
              |> list.index_map(fn(x, i) { #(i, x) })
              |> list.find_map(fn(x) {
                let #(idx, f) = x
                use #(field_name, field_type) <- result.try({
                  case f {
                    g.LabelledVariantField(item:, label:) -> Ok(#(label, item))
                    g.UnlabelledVariantField(..) -> Error(Nil)
                  }
                })
                use <- bool.guard(field_name != field, Error(Nil))
                Ok(#(idx, field_name, field_type))
              })
            })

            let field = CustomTypeVariantLabelledField(
              custom_type:,
              variant:,
              field_idx:,
              field_name:,
              field_type:,
            )

            let gens =
              calls
              |> list.map(fn(call) {
                let TopLevelCall(call: gen, opts:, ..) = call
                gen.Gen1(module_path: gen.0, func: gen.1, opts: gen.Opts(raw: opts))
              })

            let fields: Dict(CustomTypeVariantLabelledField, List(Gen1)) =
              dict.from_list([#(field, gens)])

            Ok(#([], fields))
          }

          None, None -> {
            let gens =
              calls
              |> list.map(fn(call) {
                let TopLevelCall(call: gen, opts:, ..) = call
                #(gen, opts)
              })

            Ok(#(gens, dict.new()))
          }
        }
      })

      let opts =
        tl.custom_type_opts
        |> dict.to_list
        |> list.map(fn(x) {
          let CustomTypeOptsKey(type_:, variant:, field:) = x.0

          let field =
            field
            |> option.lazy_unwrap(fn() {
              // io.println_error("[deriv] using empty string for field: " <> string.inspect(x))
              ""
            })

          #(#(type_, variant, field), x.1)
        })
        |> dict.from_list

      Ok(#(def.def, TypeGens(gens:, opts:, fields:)))
    }
  })
  |> dict.to_list
  |> list.map(pair.second)
  |> result.values
  |> Ok
}

pub type TopLevel {
  TopLevel(
    calls: List(TopLevelCall),
    custom_type_opts: CustomTypeOpts,
  )
}

type CustomTypeOpts = Dict(CustomTypeOptsKey, List(String))

pub type CustomTypeOptsKey {
  CustomTypeOptsKey(
    type_: String,
    variant: Option(String),
    field: Option(String),
  )
}

fn to_opt_key(
  ref ref: Ref,
) -> CustomTypeOptsKey {
  case ref {
    CustomTypeRef(def:, variant:, field:) ->
      CustomTypeOptsKey(type_: def.def.definition.name, variant:, field:)

    FunctionRef(..) ->
      panic as "top-level opts for func refs currently unsupported"
  }
}

// pub type CustomTypeOpts {
//   CustomTypeOpts(dict: Dict(#(Option(String), Option(String)), String))
// }

pub fn parse_top_level(
  ctx ctx: gen.Context,
  //
  get_custom_type get_custom_type: fn(Option(String), String) -> Result(TypeDef, String),
  get_function get_function: fn(Option(String), String) -> Result(Def(g.Function), String),
) -> TopLevel {
  let lines =
    ctx.file.src
    |> string.split("\n")
    |> list.filter(fn(l) { bool.negate(string.is_empty(l))})

  let zero = TopLevel(calls: [], custom_type_opts: dict.new())

  lines
  |> list.fold(zero, fn(acc, line) {
    parse_top_level_line(line:, acc:, ctx:, get_custom_type:, get_function:)
  })
}

pub fn parse_top_level_line(
  line line: String,
  //
  acc acc: TopLevel,
  //
  ctx ctx: gen.Context,
  //
  get_custom_type get_custom_type: fn(Option(String), String) -> Result(TypeDef, String),
  get_function get_function: fn(Option(String), String) -> Result(Def(g.Function), String),
) -> TopLevel {
  let assert Ok(magic_comment_start_re) = re.from_string("^[/][/][$]\\s*")

  case re.split(magic_comment_start_re, line) {
    ["", raw] -> {
      let raw = string.trim_start(raw)

      parse_top_level_opts(raw:, ctx:, get_custom_type:, get_function:)
      |> result.map(fn(ref_opts) {
        let key = to_opt_key(ref_opts.0)

        let new = [ref_opts.1]

        TopLevel(..acc, custom_type_opts: acc.custom_type_opts |> dict.upsert(key, fn(opts) {
          opts
          |> option.map(list.append(_, new))
          |> option.unwrap(new)
        }))
      })
      |> result.lazy_or(fn() {
        parse_top_level_call(raw:, ctx:, get_custom_type:, get_function:)
        |> result.map(fn(call) {
          TopLevel(..acc, calls: acc.calls |> list.append([call]))
        })
      })
      |> fn(result) {
        case result {
          Ok(acc) -> acc
          Error(err) -> panic as err
        }
      }
    }

    [] | [_] | _ -> acc
  }
}

pub fn parse_top_level_call(
  raw raw: String,
  //
  ctx ctx: gen.Context,
  //
  get_custom_type get_custom_type: fn(Option(String), String) -> Result(TypeDef, String),
  get_function get_function: fn(Option(String), String) -> Result(Def(g.Function), String),
) -> Result(TopLevelCall, String) {
  let subject_call_re = ident_re()

  use #(
    re.Match(content: subject, ..),
    re.Match(content: call, ..),
  ) <- result.try({
    case re.scan(subject_call_re, raw) {
      [subject, call, ..] -> Ok(#(subject, call))
      _ -> Error("Unable to parse top-level call from: " <> raw)
    }
  })

  let opts =
    raw
    |> string.drop_start(string.length(subject))
    |> string.trim_start
    |> string.drop_start(string.length(call))
    |> string.trim_start

  use ident <- result.try(parse_ident(subject, file: ctx.file))
  use subject <- result.try(resolve_ident(ident:, get_custom_type:, get_function:, ctx:))

  use ident <- result.try(parse_ident(call, file: ctx.file))
  use call <- result.try(
    case ident.rest |> list.first {
      Ok(func) -> Ok(#(ident.module, func))
      Error(_) -> Error("Invalid ident: " <> raw <> " " <> string.inspect(ident))
  })

  Ok(TopLevelCall(subject:, call:, opts:))
}

fn parse_top_level_opts(
  raw raw: String,
  //
  ctx ctx: gen.Context,
  //
  get_custom_type get_custom_type: fn(Option(String), String) -> Result(TypeDef, String),
  get_function get_function: fn(Option(String), String) -> Result(Def(g.Function), String),
) -> Result(#(Ref, String), String) {
  let assert Ok(re) =
    "([./\\w]+)\\s+[$]\\s+(.+)" |> re.from_string

  use #(str, opts_str) <- result.try({
    case re.scan(re, raw) {
      [re.Match(submatches: [Some(ident), Some(opts_str)], ..)] -> Ok(#(ident, opts_str))
      _ -> Error("No top-level opts match: " <> raw)
    }
  })

  use ident <- result.try(parse_ident(str, ctx.file))
  use ref <- result.try(resolve_ident(ident:, get_custom_type:, get_function:, ctx:))

  Ok(#(ref, opts_str))
}
