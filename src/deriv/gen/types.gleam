import bchase/function
import bchase/lens.{type Lens}
import bchase/list.{push as list_push} as _
import bchase/monad/read_write_result as monad
import glance as g
import gleam/bool
import gleam/dict.{type Dict}
import gleam/list
import gleam/option.{None, type Option, Some}
import gleam/pair
import gleam/result
import gleam/set.{type Set}
import gleam/string
import tom
import gleam/regexp as re

pub const z = g.Span(-1, -1)

pub const type_name = "GenDef"
pub type GenDef {
  VariantClauseCaseExprGen(
    clauses: List(Gen(g.Clause, #(g.Variant, TypeDef))),
  )
  CustomTypeDeriveExprGen(
    gens: List(Gen(Nil, g.Definition(g.CustomType))),
  )
  CustomTypeVariantLabelledFieldDeriveExprGen(
    gens: List(Gen(Nil, CustomTypeVariantLabelledField)),
  )
}

pub type CustomTypeVariantLabelledField {
  CustomTypeVariantLabelledField(
    custom_type: g.CustomType,
    variant: g.Variant,
    field_idx: Int,
    field_name: String,
    field_type: g.Type,
  )
}

pub type GenVariantCaseClause(t) = Gen(t, #(g.Variant, TypeDef))

pub type Gen1 {
  Gen1(
    module_path: GleamPath,
    func: String,
    opts: Opts,
  )
}

pub type Opts {
  Opts(
    raw: String,
  )
}

pub type TypeDef {
  TypeDef(
    path: GleamPath,
    def: g.Definition(g.CustomType),
    qualified: Option(String),
  )
}

pub type Def(t) {
  Def(
    path: GleamPath,
    def: g.Definition(t),
    qualified: Option(String),
  )
}

pub type TypeGenOpts = Dict(#(String, Option(String), String), List(String))

pub type GleamPath {
  GleamPath(
    full: List(String),
    package: String,
    module: String,
  )
}

pub type GleamFile {
  GleamFile(
    path: GleamPath,
    filepath: String,
    src: String,
    ast: AST,
  )
}

pub type GleamToml {
  GleamToml(
    name: String,
    toml: Dict(String, tom.Toml),
  )
}

pub type Context {
  Context(
    // pwd: Pwd,
    toml: GleamToml,
    file: GleamFile,
  )
}

pub type AST {
  AST(
    imports: Imports,
    custom_types: Dict(String, g.Definition(g.CustomType)),
    type_aliases: Dict(String, g.Definition(g.TypeAlias)),
    constants: Dict(String, g.Definition(g.Constant)),
    functions: Dict(String, g.Definition(g.Function)),
  )
}

pub type Imports {
  Imports(
    named: Dict(String, g.Definition(g.Import)),
    discarded: List(g.Definition(g.Import)),
  )
}

pub fn all_imports(
  imports imports: Imports,
) -> List(g.Definition(g.Import)) {
  [
    imports.discarded,
    imports.named |> dict.values,
  ]
  |> list.flatten
}

pub fn find_import(
  imports imports: Imports,
  path path: GleamPath
) -> Result(g.Definition(g.Import), Nil) {
  let module = path.full |> string.join("/")

  imports
  |> all_imports
  |> fn(is) {
    use i <- list.find_map(is)
    use <- bool.guard(i.definition.module != module, Error(Nil))
    Ok(i)
  }
}

pub opaque type Gen(t, ctx) {
  Gen(monad: monad.ReadWriteResult(t, String, Read(ctx), Write))
}

pub opaque type Read(ctx) {
  Read(
    ctx: ctx,
    //
    file: GleamFile,
    args: Args,
    target: #(GleamPath, String),
    opts: TypeGenOpts,
    get_type: fn(Option(String), String) -> Result(TypeDef, Nil),
  )
}

pub type Args {
  Args(
    raw: String,
    named: Dict(String, String),
    rest: List(String),
  )
}

pub opaque type Write {
  Write(
    fields: Set(String), // NOTE: fields acc, used to detect need for `with_spread`
    imports: List(g.Definition(g.Import)),
    consts: List(Generated(g.Constant)),
    types: List(Generated(g.CustomType)),
    funcs: List(Generated(g.Function)),
  )
}

pub fn gen_imports(
  write write: Write,
) -> List(g.Definition(g.Import)) {
  write.imports
}

pub fn gen_consts(
  write write: Write,
) -> List(Generated(g.Constant)) {
  write.consts
}

pub fn gen_types(
  write write: Write,
) -> List(Generated(g.CustomType)) {
  write.types
}

pub fn gen_funcs(
  write write: Write,
) -> List(Generated(g.Function)) {
  write.funcs
}

@internal
pub const lens_opts = lens.Lens(get: get_opts, set: set_opts)
fn get_opts(x: Read(opts)) { x.opts }
fn set_opts(x: Read(opts), opts) { Read(..x, opts:)}
const lens_ctx = lens.Lens(get: get_ctx, set: set_ctx)
fn get_ctx(x: Read(ctx)) { x.ctx }
fn set_ctx(x: Read(ctx), ctx) { Read(..x, ctx:)}
const lens_file = lens.Lens(get: get_file, set: set_file)
fn get_file(x: Read(file)) { x.file }
fn set_file(x: Read(file), file) { Read(..x, file:)}
const lens_args = lens.Lens(get: get_args, set: set_args)
fn get_args(x: Read(ctx)) { x.args }
fn set_args(x: Read(ctx), args) { Read(..x, args:)}
const lens_get_type = lens.Lens(get: get_get_type, set: set_get_type)
fn get_get_type(x: Read(ctx)) { x.get_type }
fn set_get_type(x: Read(ctx), get_type) { Read(..x, get_type:)}
// const lens_target = lens.Lens(get: get_target, set: set_target)
// fn get_target(x: Read(ctx)) { x.target }
// fn set_target(x: Read(ctx), target) { Read(..x, target:)}

const lens_fields = lens.Lens(get: get_fields, set: set_fields)
fn get_fields(x: Write) { x.fields }
fn set_fields(x: Write, fields) { Write(..x, fields:)}
const lens_imports = lens.Lens(get: get_imports, set: set_imports)
fn get_imports(x: Write) { x.imports }
fn set_imports(x: Write, imports) { Write(..x, imports:)}
const lens_consts = lens.Lens(get: get_consts, set: set_consts)
fn get_consts(x: Write) { x.consts }
fn set_consts(x: Write, consts) { Write(..x, consts:)}
const lens_types = lens.Lens(get: get_types, set: set_types)
fn get_types(x: Write) { x.types }
fn set_types(x: Write, types) { Write(..x, types:)}
const lens_funcs = lens.Lens(get: get_funcs, set: set_funcs)
fn get_funcs(x: Write) { x.funcs }
fn set_funcs(x: Write, funcs) { Write(..x, funcs:)}

pub fn do(
  gen gen: Gen(a, ctx),
  cont cont: fn(a) -> Gen(b, ctx),
) -> Gen(b, ctx) {
  bind(gen, cont)
}

pub fn try(
  gen gen: Gen(Result(a, String), ctx),
  cont cont: fn(a) -> Gen(b, ctx),
) -> Gen(b, ctx) {
  use result <- bind(gen)
  case result {
    Ok(x) -> cont(x)
    Error(err) -> fail(err)
  }
}

pub fn sequence(
  gens gens: List(Gen(a, ctx)),
  cont cont: fn(List(a)) -> Gen(b, ctx)
) -> Gen(b, ctx) {
  use xs <- bind(
    Gen({
      gens
      |> list.map(fn(gen) { gen.monad })
      |> monad.sequence
    })
  )

  cont(xs)
}

fn bind(
  gen gen: Gen(a, ctx),
  cont cont: fn(a) -> Gen(b, ctx),
) -> Gen(b, ctx) {
  Gen(monad.bind(gen.monad, fn(x) { cont(x).monad }))
}

fn pure(
  val val: val,
) -> Gen(val, ctx) {
  Gen(monad.pure(val))
}

fn fail(
  err err: String,
) -> Gen(val, ctx) {
  Gen(monad.fail(err))
}

@internal
pub fn read(
  from lens: Lens(Read(ctx), v),
  cont cont: fn(v) -> Gen(t, ctx)
) -> Gen(t, ctx) {
  Gen(monad.read(lens, fn(v) { cont(v).monad }))
}

fn writes(
  at lens: Lens(Write, vs),
  cont cont: fn(vs) -> Gen(t, ctx)
) -> Gen(t, ctx) {
  Gen(monad.writes(lens, fn(w) { cont(w).monad }))
}

fn write(
  val new: v,
  into lens: Lens(Write, vs),
  using f: fn(vs, v) -> vs,
  cont cont: fn() -> Gen(t, ctx),
) -> Gen(t, ctx) {
  Gen(monad.write(new, lens, f, fn() { cont().monad }))
}

fn map(
  gen gen: Gen(a, ctx),
  apply f: fn(a) -> b,
) -> Gen(b, ctx) {
  Gen(monad.map(gen.monad, f))
}

fn map_m(
  list xs: List(a),
  apply f: fn(a) -> Gen(b, ctx),
) -> Gen(List(b), ctx) {
  Gen(monad.map_m(xs, fn(x) { f(x).monad }))
}

fn ok(
  result result: Result(t, e),
  err err: fn(e) -> String
) -> Gen(t, ctx) {
  Gen(monad.ok(result, err))
}

pub fn run_gen(
  gen gen: Gen(t, ctx),
  ctx ctx: ctx,
  file file: GleamFile,
  args args: Args,
  opts opts: TypeGenOpts,
  target target: #(GleamPath, String),
  get_type get_type: fn(Option(String), String) -> Result(TypeDef, Nil),
) -> #(Result(t, String), Write) {
  gen.monad
  |> monad.run_(
    read: Read(ctx:, file:, args:, opts:, target:, get_type:),
    write: Write(fields: set.new(), imports: [], consts: [], types: [], funcs: []),
  )
}

//

pub type Generated(t) {
  Generated(
    def: g.Definition(t),
    overwrite: Bool,
  )
}

pub fn ensure_imports(
  def def: List(g.Definition(g.Import)),
  cont cont: fn() -> Gen(t, ctx),
) -> Gen(t, ctx) {
  use <- write(def, lens_imports, list.append)
  cont()
}

pub fn ensure_import(
  def def: g.Definition(g.Import),
  cont cont: fn() -> Gen(t, ctx),
) -> Gen(t, ctx) {
  use <- write(def, lens_imports, list_push)
  cont()
}

pub fn ensure_const(
  def def: g.Definition(g.Constant),
  cont cont: fn() -> Gen(t, ctx),
) -> Gen(t, ctx) {
  use <- write(def, lens_consts, fn(defs, def) { list_push(defs, Generated(def:, overwrite: False)) })
  cont()
}

pub fn overwrite_const(
  def def: g.Definition(g.Constant),
  cont cont: fn() -> Gen(t, ctx),
) -> Gen(t, ctx) {
  use <- write(def, lens_consts, fn(defs, def) { list_push(defs, Generated(def:, overwrite: True)) })
  cont()
}


pub fn ensure_custom_type(
  def def: g.Definition(g.CustomType),
  cont cont: fn() -> Gen(t, ctx),
) -> Gen(t, ctx) {
  use <- write(def, lens_types, fn(defs, def) { list_push(defs, Generated(def:, overwrite: False)) })
  cont()
}

pub fn overwrite_custom_type(
  def def: g.Definition(g.CustomType),
  cont cont: fn() -> Gen(t, ctx),
) -> Gen(t, ctx) {
  use <- write(def, lens_types, fn(defs, def) { list_push(defs, Generated(def:, overwrite: True)) })
  cont()
}

pub fn ensure_func(
  def def: g.Definition(g.Function),
  cont cont: fn() -> Gen(t, ctx),
) -> Gen(t, ctx) {
  use <- write(def, lens_funcs, fn(defs, def) { list_push(defs, Generated(def:, overwrite: False)) })
  cont()
}

pub fn overwrite_func(
  def def: g.Definition(g.Function),
  cont cont: fn() -> Gen(t, ctx),
) -> Gen(t, ctx) {
  use <- write(def, lens_funcs, fn(defs, def) { list_push(defs, Generated(def:, overwrite: True)) })
  cont()
}

pub fn short(field: String) -> g.Field(t) {
  g.ShorthandField(field)
}

//

pub fn named_gen_param_or(
  name name: String,
  parse f: fn(String) -> Result(a, Nil),
  default default: a,
  cont cont: fn(a) -> Gen(b, ctx),
) -> Gen(b, ctx) {
  use result <- named_gen_param_str(name)

  result
  |> result.try(f)
  |> result.unwrap(default)
  |> cont
}

pub fn named_gen_param(
  name name: String,
  parse f: fn(String) -> Result(a, Nil),
  cont cont: fn(Result(a, Nil)) -> Gen(b, ctx),
) -> Gen(b, ctx) {
  use result <- named_gen_param_str(name)

  result
  |> result.try(f)
  |> cont
}

pub fn ensure_named_gen_param(
  name name: String,
  parse f: fn(String) -> Result(t, String),
) -> Gen(t, ctx) {
  use str <- ensure_named_gen_param_str(name)
  ok(f(str), fn(err) {
    "named gen param " <> string.inspect(#(name, str)) <> " parse failed with err: " <> string.inspect(err)
  })
}

pub fn ensure_named_gen_param_str(
  name name: String,
  cont cont: fn(String) -> Gen(t, ctx),
) -> Gen(t, ctx) {
  use args <- read(lens_args)
  use result <- named_gen_param_str(name)
  use str <- bind(ok(result, fn(_err) {
    "named gen param " <> string.inspect(name) <> " but got: " <> string.inspect(args)
  }))
  cont(str)
}

pub fn named_gen_param_str(
  name name: String,
  cont cont: fn(Result(String, Nil)) -> Gen(t, ctx),
) -> Gen(t, ctx) {
  use args <- read(lens_args)
  cont(dict.get(args.named, name))
}

pub fn has_gen_param(
  str str: String,
  cont cont: fn(Bool) -> Gen(t, ctx),
) -> Gen(t, ctx) {
  use args <- read(lens_args)

  args.rest
  |> list.any(fn(token) { token == str })
  |> cont
}

//

pub fn success(val: t) -> Gen(t, ctx) {
  pure(val)
}

pub fn failure(msg: String) -> Gen(t, ctx) {
  fail(msg)
}

pub fn file(
  cont cont: fn(GleamFile) -> Gen(t, ctx),
) -> Gen(t, ctx) {
  use file <- read(lens_file)
  cont(file)
}

pub fn args(
  cont cont: fn(Args) -> Gen(t, ctx),
) -> Gen(t, ctx) {
  use args <- read(lens_args)
  cont(args)
}

pub fn opts(
  cont cont: fn(TypeGenOpts) -> Gen(t, g.Definition(g.CustomType)),
) -> Gen(t, g.Definition(g.CustomType)) {
  use opts <- read(lens_opts)
  cont(opts)
}

pub fn field(
  cont cont: fn(CustomTypeVariantLabelledField) -> Gen(t, CustomTypeVariantLabelledField),
) -> Gen(t, CustomTypeVariantLabelledField) {
  use read <- read(lens.identity)
  let field = read.ctx
  cont(field)
}

pub fn custom_type(
  cont cont: fn(g.CustomType) -> Gen(t, g.Definition(g.CustomType)),
) -> Gen(t, g.Definition(g.CustomType)) {
  use ct <- custom_type_def()
  cont(ct.definition)
}

pub fn custom_type_def(
  cont cont: fn(g.Definition(g.CustomType)) -> Gen(t, g.Definition(g.CustomType)),
) -> Gen(t, g.Definition(g.CustomType)) {
  use td <- read(lens_ctx)
  cont(td)
}

pub fn variant(
  cont cont: fn(g.Variant, TypeDef) -> GenVariantCaseClause(t),
) -> GenVariantCaseClause(t) {
  use #(var, td) <- read(lens_ctx)
  cont(var, td)
}

pub fn type_params(
  type_ type_: g.Type,
  cont cont: fn(List(#(g.Type, Result(TypeDef, String)))) -> Gen(t, ctx),
) -> Gen(t, ctx) {
  use params <- bind(for_named_type(type_, fn(nt) { nt.parameters }))

  use types <- bind(
    params
    |> map_m(fn(t) {
      get_type_def_for(t)
      |> map(pair.new(t, _))
    })
  )

  cont(types)
}

pub type NamedType {
  NamedType(
    name: String,
    module: Option(String),
    parameters: List(g.Type),
  )
}

fn for_named_type(
  type_ type_: g.Type,
  apply f: fn(NamedType) -> t,
) -> Gen(t, ctx) {
  case type_ {
    g.NamedType(name:, module:, parameters:, ..) ->
      pure(f(NamedType( name:, module:, parameters:)))

    _ ->
      fail("expected a `glance.NamedType`, but got: " <> string.inspect(type_))
  }
}

pub fn pun_variant_named_param(
  name name: String,
  cont cont: fn(g.Field(a), g.Type, Result(TypeDef, String)) -> GenVariantCaseClause(t),
) -> GenVariantCaseClause(t) {
  use var, _td <- variant()

  use t <- bind(find_named_param(var, name) |> fn(result) {
    case result {
      Ok(x) -> pure(x)
      Error(_err) -> fail("no parameter named " <> string.inspect(name) <> " on: " <> string.inspect(var))
    }
  })

  use td <- bind(get_type_def_for(t))

  use <- write(name |> list.wrap |> set.from_list, lens_fields, set.union)

  cont(short(name), t, td)
}

fn find_named_param(
  variant variant: g.Variant,
  name name: String,
) -> Result(g.Type, Nil) {
  list.find_map(variant.fields, fn(field) {
    case field {
      g.LabelledVariantField(label:, item:) if label == name -> Ok(item)
      _ -> Error(Nil)
    }
  })
}

pub fn get_type_def_by(
  mod mod: Option(String),
  type_ type_: String,
) -> Gen(Result(TypeDef, String), a) {
  use get_type <- read(lens_get_type)
  case get_type(mod, type_) {
    Ok(t) ->
      pure(Ok(t))

    Error(Nil) ->
      pure(Error(string.join([
        "`get_type_def_by` failed to find module / type: ",
        string.inspect(mod),
        " / ",
        string.inspect(type_),
      ], "")))
  }
}

pub fn get_type_def_for(
  type_ type_: g.Type,
) -> Gen(Result(TypeDef, String), a) {
  case type_ {
    g.NamedType(module:, name:, ..) ->
      get_type_def_by(module, name)

    _ ->
      pure(Error(string.join([
        "`get_type_def_for` needs `glance.NamedType`, got: ",
        string.inspect(type_),
      ], "")))
  }
}

pub fn custom_type_variant_labelled_field_success(
) -> Gen(Nil, CustomTypeVariantLabelledField) {
  success(Nil)
}

pub fn variant_clause_success(
  expr expr: g.Expression,
) -> GenVariantCaseClause(g.Clause) {
  use variant, type_def <- variant()
  use fields <- writes(lens_fields)

  use file <- read(lens_file)

  let variant =
    scope_custom_type_variant(
      type_def:,
      variant:,
      in: file,
    )

  let module =
    variant.module
    |> option.map(fn(str) {
      case str |> string.ends_with(".") {
        True -> str
        False -> str <> "." // TODO patch `glance_printer` to handle this correctly
      }
    })

  let pattern = g.PatternVariant(z,
    module:,
    constructor: variant.name,
    arguments: fields |> set.map(g.ShorthandField) |> set.to_list,
    with_spread: set.is_empty(fields),
  )

  pure(g.Clause([[pattern]], None, expr))
}

pub fn variant_clause_failure(
  msg msg: String
) -> GenVariantCaseClause(t) {
  fail(msg)
}

//

pub fn local_custom_type_src(
  type_ type_: g.CustomType,
  cont cont: fn(String) -> Gen(t, ctx),
) -> Gen(t, ctx) {
  use GleamFile(ast:, src:, ..) <- read(lens_file)

  let t = string.inspect(type_)

  case ast.custom_types |> dict.get(type_.name) {
    Ok(g.Definition(_, g.CustomType(location: span, ..))) ->
      case read_span(src:, span:) {
        Ok(src) ->
          cont(src)

        Error(Nil) ->
          failure("couldn't read local custom type src for span " <> string.inspect(span) <> " in " <> t)
      }

    Error(Nil) ->
      failure("couldn't find local custom type: " <> t)
  }
}

//

pub type FileScoped(t) {
  FileScoped(
    module: Option(String),
    name: String,
  )
}

pub fn scope_custom_type_variant(
  type_def td: TypeDef,
  variant variant: g.Variant,
  in file: GleamFile,
) -> FileScoped(g.Variant) {
  {
    use <- bool.guard(td.path == file.path, Error(Nil))

    use i <- result.try(file.ast.imports |> find_import(td.path))

    use path <- result.try(i.definition.module |> parse_gleam_module_path |> result.replace_error(Nil))

    case i.definition.alias, path.module {
      // use name of import module if not discarded
      Some(g.Named(module)), _ |
      None, module -> {
        let module = Some(module)

        {
          use i <- list.find_map(i.definition.unqualified_values)
          use <- bool.guard(i.name != variant.name, Error(Nil))

          case i.alias {
            None ->
              Ok(FileScoped(module:, name: variant.name))

            Some(unqualified_alias) ->
              Ok(FileScoped(module: None, name: unqualified_alias))
          }
        }
        |> result.or(
          Ok(FileScoped(module:, name: variant.name))
        )
      }

      // use unqualified import value name or alias if discarded
      Some(g.Discarded( _)), _ -> {
        use i <- list.find_map(i.definition.unqualified_values)
        use <- bool.guard(i.name != variant.name, Error(Nil))
        case i.alias {
          None ->
            Ok(FileScoped(module: None, name: variant.name))

          Some(name) ->
            Ok(FileScoped(module: None, name:))
        }
      }
    }
  }
  |> result.unwrap(FileScoped(module: None, name: variant.name))
}

//

pub fn parse_gleam_module_path(
  path path: String,
) -> Result(GleamPath, Nil) {
  case string.split(path, "/") {
    [] -> Error(Nil)
    [package, ..rest] as full ->
      case rest |> list.reverse {
        [] -> Ok(GleamPath(package:, module: package, full:))
        [module, ..] -> Ok(GleamPath(package:, module:, full:))
      }
  }
}

//

fn read_span(
  src src: String,
  span span: g.Span,
) -> Result(String, Nil) {
  use <- bool.guard(span.end > string.length(src), Error(Nil))
  Ok(string.slice(src, span.start, span.end - span.start))
}

// TODO rename & mv
pub fn to_glance_type(
  type_ type_: g.CustomType,
  module module: Option(String),
) -> g.Type {
  g.NamedType(z,
    module:,
    name: type_.name,
    parameters: type_.parameters |> list.map(g.VariableType(z, _)),
  )
}

// TODO unify

pub fn keyed_opt_re() -> re.Regexp {
  let assert Ok(re) =
    "([-\\w]+)[:]([^ ]+)$"
    |> re.from_string

  re
}

pub fn unkeyed_opts(
  opts opts: Opts,
) -> List(String) {
  let assert Ok(ws_re) = "\\s+" |> re.from_string

  let keyed_opt_re = keyed_opt_re()

  opts.raw
  |> re.split(ws_re, _)
  |> list.filter(fn(str) { !re.check(keyed_opt_re, str) })
}

pub fn keyed_opt(
  opts opts: Opts,
  key target: String,
  parse parse: fn(String) -> Result(t, String)
) -> Result(t, String) {
  let assert Ok(re) =
    "([-\\w]+)[:]([^ ]+)"
    |> re.from_string

  opts.raw
  |> re.scan(re, _)
  |> list.find_map(fn(match) {
    case match.submatches {
      [Some(key), Some(val)] if key == target -> Ok(val)
      _ -> Error(Nil)
    }
  })
  |> result.replace_error("key `" <> target <> "` not found")
  |> result.try(parse)
}
