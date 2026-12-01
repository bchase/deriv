import bchase/io
import gleam/dict
import gleam/option.{type Option, Some, None}
import deriv/gen/types.{type GleamFile, type GleamToml, type TypeDef, type Context, Context}
import deriv/internal/gen
import gleam/string
import gleam/list
import gleam/result
import simplifile
import glance as g
import deriv/internal/parser

type Foo {
  Bar(
    baz: String,
  )
}

pub fn main() {
  let assert Ok(toml) = gen.gleam_toml()
    as "`gen` failed to load `gleam.toml` in pwd"

  let assert Ok(file) =
    gen.load_gleam_file("src/deriv/internal/debug.gleam")
    as "read this file"

  let ctx = Context(toml:, file:)

  let get_custom_type = fn(mod, type_) {
    gen.get_custom_type(mod:, type_:, ctx:)
    |> result.map_error(string.inspect)
  }

  let get_function = fn(mod, func) {
    gen.get_function(mod:, func:, ctx:)
    |> result.map_error(string.inspect)
  }

  {
    // let raw = "deriv/internal/debug.Foo.Bar.baz derive.abc xyz 123"
    // parser.parse_top_level_call(raw:, ctx:, get_custom_type:, get_function:)
    parser.parse_top_level(ctx:, get_custom_type:, get_function:)
    |> fn(tl) {
      tl
      // list.each(tl.calls, fn(x) { echo x })
      // list.each(tl.custom_type_opts |> dict.to_list, fn(x) { #("TopLevel opts: ", string.inspect(x)) |> echo })
      // dict.each(tl.opts, fn(k, v) {
      //   let vs = v.dict |> dict.to_list |> list.map(string.inspect) |> list.map(string.append("  ", suffix: _))
      //   io.log([ k |> string.inspect, ..vs ])
      // })
    }

    parser.top_level_type_gens(ctx:, get_custom_type:, get_function:)
    |> result.map(fn(xs) {
      list.each(xs, fn(x) {
        echo x.0
        list.each(x.1.gens, fn(x) { echo x })
        dict.each(x.1.opts, fn(k, v) { echo #(k, v) })
        dict.each(x.1.fields, fn(k, v) { echo #(k, v) })
      })
      xs
    })
    // |> echo
  }
  // {
  //   use ident <- result.try(parser.parse_ident("deriv/internal/debug.Foo.Bar.baz", file:) |> result.replace_error("`parse_ident`"))
  //   use ct <- result.try(parser.resolve_ident(ident:, get_custom_type:, get_function:))

  //   use ident <- result.try(parser.parse_ident("deriv/internal/debug.main", file:) |> result.replace_error("`parse_ident`"))
  //   use func <- result.try(parser.resolve_ident(ident:, get_custom_type:, get_function:))


  //   let assert parser.CustomTypeRef(def: ct, variant:, field:) = ct
  //   let assert Some(variant) = variant
  //   let assert Some(field) = field

  //   echo ct
  //   echo #(field, parser.find_field(ct, None, field))
  //   echo #(variant, field, parser.find_field(ct, Some(variant), field))
  //   echo #(variant, parser.find_variant(ct, variant))

  //   let assert parser.FunctionRef(def: func) = func
  //   echo func

  //   Ok(Nil)
  // }
}

//$ deriv/internal/debug.Foo derive.custom_type custom type opts
//$ deriv/internal/debug.Foo.Bar.baz derive.field field opts
// //$ deriv/internal/debug.Foo.baz derive.abc xyz 123
// //$ deriv/internal/debug.Foo derive.abc xyz 123

//$ deriv/internal/debug.Foo $ abc 123
//$ deriv/internal/debug.Foo.Bar $ abc 123
//$ deriv/internal/debug.Foo.Bar.baz $ abc 123
//$ deriv/internal/debug.Foo.baz $ abc 123

// fn print_def() -> Nil {
//   {
//     use src <- result.try(simplifile.read("src/deriv/internal/debug.gleam") |> result.replace_error(Nil))
//     use module <- result.try(g.module(src) |> result.replace_error(Nil))

//     echo module.functions |> list.find(fn(f) { f.definition.name == "foo" })

//     Ok(Nil)
//   }
//   |> result.unwrap(Nil)
// }

