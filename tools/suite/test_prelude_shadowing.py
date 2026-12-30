from suite.support import (
    ORACLE_FRONT_END,
    ORACLE_REJECTED,
    compile_source,
    oracle,
    run_module,
    sources,
)

# The implicit prelude supplies defaults; ordinary imports stay strict.


def accepts(files, expected):
    dir = sources(files)
    entry = f"{dir}/main.moss"
    compiled = compile_source(entry, "lib/prelude.moss")
    assert compiled.is_module(), f"{entry}: {compiled.text()}"
    assert run_module(compiled.stdout, []) == expected
    checked = oracle(entry, [])
    assert checked.code == 0, f"{entry}: {checked.stderr}"
    assert checked.text() == expected


def rejects(files, code, phase=ORACLE_REJECTED):
    dir = sources(files)
    entry = f"{dir}/main.moss"
    compiled = compile_source(entry, "lib/prelude.moss")
    assert not (compiled.is_module()), f"{entry} unexpectedly compiled"
    assert code in compiled.text(), f"{entry}: {compiled.text()}"
    checked = oracle(entry, [])
    assert checked.code == phase, f"{entry}: {checked.stderr}"


SCALAR = "type Base;\nassume Base { fn identity(x: Base): Base { x } }\n"


def test_local_declarations_shadow_prelude_names():
    accepts(
        [
            (
                "main.moss",
                """type Base;
assume Base { fn identity(x: Base): Base { x } }
fn main() {}
""",
            )
        ],
        "",
    )


def test_explicit_names_shadow_the_prelude_and_can_be_reimported():
    accepts(
        [
            ("scalar.moss", SCALAR),
            (
                "main.moss",
                """import "./scalar.moss" as scalar;
use scalar::Base;
import "./scalar.moss" as scalar;
use scalar::Base;
assume Base { fn identity(x: Base): Base { x } }
fn main() {}
""",
            ),
        ],
        "",
    )


def test_explicit_globs_shadow_prelude_defaults():
    accepts(
        [
            ("scalar.moss", SCALAR),
            (
                "main.moss",
                """import "./scalar.moss" as scalar;
use scalar::*;
assume Base { fn local(x: Base): Base { identity(x) } }
fn main() {}
""",
            ),
        ],
        "",
    )


def test_local_detached_methods_shadow_prelude_methods():
    accepts(
        [
            (
                "main.moss",
                """type Item;
assume Item {
  fn .read(): Item;
  assume Item.read { fn read_it(x: Item): Item { x.read() } }
}
fn main() {}
""",
            )
        ],
        "",
    )


def test_explicit_module_aliases_shadow_prelude_aliases():
    accepts(
        [
            ("ops.moss", "fn go() {}\n"),
            ("main.moss", 'import "./ops.moss" as char;\nfn main() { char::go(); }\n'),
        ],
        "",
    )


def test_module_aliases_from_explicit_globs_shadow_the_prelude():
    accepts(
        [
            ("ops.moss", "fn go() {}\n"),
            ("aliases.moss", 'import "./ops.moss" as char;\n'),
            ("main.moss", 'import "./aliases.moss" as aliases;\nuse aliases::*;\nfn main() { char::go(); }\n'),
        ],
        "",
    )


def test_unshadowed_prelude_defaults_remain_available():
    accepts(
        [
            (
                "main.moss",
                """use std::base::ReferenceBase;
type Local;
assume ReferenceBase { fn main() { bind StdBase; print("defaults"); putchar(char::newline); } }
""",
            )
        ],
        "defaults\n",
    )


def test_shadowing_does_not_change_bindings_in_other_modules():
    accepts(
        [
            (
                "helper.moss",
                """use std::base::ReferenceBase;
assume ReferenceBase { fn report() { bind StdBase; print("prelude"); putchar(char::newline); } }
""",
            ),
            (
                "main.moss",
                """import "./helper.moss" as helper;
use helper::report;
use std::base::ReferenceBase;
assume ReferenceBase {
  fn print() { bind StdBase; println("local"); }
  fn main() { bind StdBase; print(); report(); print(); }
}
""",
            ),
        ],
        "local\nprelude\nlocal\n",
    )


def test_conflicting_explicit_imports_still_fail_in_either_order():
    for first, second in [("a", "b"), ("b", "a")]:
        for names in ["Base", "*"]:
            main = f"""import "./{first}.moss" as {first};
use {first}::{names};
import "./{second}.moss" as {second};
use {second}::{names};
fn main() {{}}
"""
            rejects(
                [("a.moss", "type Base;\n"), ("b.moss", "type Base;\n"), ("main.moss", main)], "!E "
            )


def test_explicit_imports_conflict_with_local_declarations():
    rejects(
        [
            ("scalar.moss", SCALAR),
            ("main.moss", 'import "./scalar.moss" as scalar;\nuse scalar::Base;\ntype Base;\nfn main() {}\n'),
        ],
        "!E ",
    )


def test_an_explicit_standard_library_glob_is_an_ordinary_import():
    rejects([("main.moss", 'use std::base::*;\ntype Base;\nfn main() {}\n')], "!E ")


def test_implicit_prelude_names_are_not_reexported():
    rejects(
        [
            ("helper.moss", "fn exported() {}\n"),
            ("main.moss", 'import "./helper.moss" as helper;\nuse helper::Base;\nfn main() {}\n'),
        ],
        "!C ",
        ORACLE_FRONT_END,
    )


def test_explicit_named_imports_can_reexport_prelude_symbols():
    accepts(
        [
            ("helper.moss", 'use std::base::Base;\n'),
            (
                "main.moss",
                """import "./helper.moss" as helper;
use helper::Base;
assume Base { fn check_base() {} }
fn main() {}
""",
            ),
        ],
        "",
    )


def test_a_named_import_promotes_a_glob_binding_to_an_export():
    accepts(
        [
            ("helper.moss", 'use std::base::*;\nuse std::base::Base;\n'),
            (
                "main.moss",
                """import "./helper.moss" as helper;
use helper::Base;
assume Base { fn check_base() {} }
fn main() {}
""",
            ),
        ],
        "",
    )


def test_reference_base_requires_an_explicit_import():
    rejects([("main.moss", "assume ReferenceBase { fn main() {} }\n")], "!B ")


def test_module_alias_shadows_prelude_declaration():
    accepts(
        [
            ("ops.moss", "fn go() {}\n"),
            ("main.moss", 'import "./ops.moss" as float;\nfn main() { float::go(); }\n'),
        ],
        "",
    )


def test_local_declaration_shadows_prelude_module_alias():
    for call, code in [("putchar(char::newline)", "!D "), ("let n = chars::a.char::code()", "?K ")]:
        main = f"""use std::base::ReferenceBase;
use std::char as chars;
fn char() {{}}
assume ReferenceBase {{ fn main() {{ bind StdBase; {call}; }} }}
"""
        rejects([("main.moss", main)], code)


def test_reexported_alias_and_detached_name_share_a_spelling():
    accepts(
        [
            ("ops.moss", "fn go() {}\n"),
            ("exports.moss", 'import "./ops.moss" as ops;\nfn .ops();\n'),
            (
                "main.moss",
                'import "./exports.moss" as exports;\nuse exports::ops as renamed;\nuse .exports::ops;\nfn main() { renamed::go(); }\n',
            ),
        ],
        "",
    )


def test_module_aliases_conflict_with_ordinary_declarations():
    rejects(
        [
            ("ops.moss", "fn go() {}\n"),
            ("main.moss", 'import "./ops.moss" as same;\nfn same() {}\nfn main() {}\n'),
        ],
        "!E ",
    )


def test_explicit_globs_enforce_dotless_collisions_in_both_orders():
    imported = ['import "./names.moss" as names;\nuse names::*;', 'import "./aliases.moss" as aliases;\nuse aliases::*;']
    for declarations in (imported, list(reversed(imported))):
        rejects(
            [
                ("names.moss", "fn same() {}\n"),
                ("aliases.moss", 'import "./names.moss" as same;\n'),
                ("main.moss", "\n".join([*declarations, "fn main() {}", ""])),
            ],
            "!E ",
        )


def test_use_follows_qualified_exports_and_earlier_selections():
    accepts(
        [
            ("leaf.moss", "fn run() {}\n"),
            ("tree.moss", 'import "./leaf.moss" as leaf;\n'),
            ("facade.moss", 'use tree::leaf as api;\nimport "./tree.moss" as tree;\n'),
            (
                "main.moss",
                """import "./facade.moss" as facade;
use facade::api as local;
use local::run as go;
use facade::api::run;
fn main() { go(); run(); }
""",
            ),
        ],
        "",
    )


def test_use_can_follow_a_glob_alias_without_reexporting_it():
    accepts(
        [
            ("leaf.moss", "fn run() {}\n"),
            ("tree.moss", 'import "./leaf.moss" as leaf;\n'),
            ("api.moss", 'import "./tree.moss" as tree;\nuse tree::*;\nuse leaf::run;\n'),
            ("main.moss", 'import "./api.moss" as api;\nfn main() { api::run(); }\n'),
        ],
        "",
    )


def test_use_needs_an_in_scope_module():
    for text in [
        "use host::WasiStd;\nuse std::wasi as host;",
        "use std::wasi::WasiStd;\ntype std;",
        "use std::int::Int::*;",
    ]:
        directory = sources([("main.moss", text + "\nfn main() {}\n")])
        entry = f"{directory}/main.moss"
        assert "!D " in compile_source(entry, "lib/prelude.moss").text()
        assert oracle(entry, []).code == ORACLE_FRONT_END


def test_prelude_closure_is_independent_of_directory():
    directory = sources(
        [
            ("lib/prelude.moss", 'import "../shared.moss" as shared;\nuse shared::run;\n'),
            ("shared.moss", "fn run() {}\n"),
            ("lib/main.moss", 'import "../shared.moss" as direct;\nuse direct::run;\nfn main() { shared::run(); run(); }\n'),
        ]
    )
    entry = f"{directory}/lib/main.moss"
    prelude = f"{directory}/lib/prelude.moss"
    assert compile_source(entry, prelude).is_module()
    assert oracle(entry, [], prelude=prelude).code == 0


def test_combined_imports_and_shared_prefix_lists():
    accepts(
        [
            ("ops.moss", "fn one() {}\nfn two() {}\nfn .read_item();\n"),
            ("api.moss", 'import "./ops.moss" as ops use one as first, two, .read_item as .fetch,;\n'),
            (
                "main.moss",
                """import "./api.moss" as api use first, .fetch as .read_item;
use api::ops::{one, two as second, .read_item as .get_item,};
use .api::ops::read_item as .get_item;
fn main() { first(); one(); second(); api::two(); }
""",
            ),
        ],
        "",
    )


def test_unnamed_imports_have_distinct_private_aliases():
    files = [
        ("left.moss", "fn left_run() {}\n"),
        ("right.moss", "fn right_run() {}\n"),
        ("api.moss", 'import "./left.moss" use left_run;\nimport "./right.moss" use *;\n'
                     'fn both() { left_run(); right_run(); }\n'),
    ]
    accepts(
        files + [("main.moss", 'import "./api.moss" use left_run, both;\n'
                               'fn left() {}\nfn main() { left_run(); both(); }\n')],
        "",
    )
    for name in ("left", "right", "right_run"):
        rejects(
            files + [("main.moss", f'import "./api.moss" use {name};\nfn main() {{}}\n')],
            "!C ",
            ORACLE_FRONT_END,
        )


def test_selection_lists_reject_mixed_globs_and_qualifiers():
    for directive in [
        'import "./missing.moss" use one, *;',
        'import "./missing.moss" as m use ;',
        'use std::int::*, one;',
        'use std::int::one, zero;',
        'use std::int::{};',
        'use std::int::{one, *};',
        'use std::int::{one, int::zero};',
        'use std::num::.add;',
        'use .std::num::*;',
        'use .std::num::{add, sub};',
        'use .std::num::add as plus;',
        'use std::num::{.add as plus};',
        'use std::int::one as .first;',
    ]:
        directory = sources([("main.moss", directive + "\nfn main() {}\n")])
        entry = f"{directory}/main.moss"
        assert compile_source(entry, "lib/prelude.moss").text() == f"!G {entry}\n"
        assert oracle(entry, []).code == ORACLE_FRONT_END


def test_local_use_shadows_until_the_end_of_the_block():
    accepts(
        [
            ("a.moss", "fn run(x: ()) {}"),
            ("b.moss", "fn run(x: (), y: ()) {}"),
            (
                "main.moss",
                """import "./a.moss" as a;
import "./b.moss" as b;
fn run() {}
fn main() {
  run();
  use a::run;
  run(());
  { use b::*; run((), ()); };
  run(());
}
fn sibling() { run(); }
""",
            ),
        ],
        "",
    )


def test_local_use_in_assume_and_functor():
    accepts(
        [
            ("ops.moss", "type Item = (); fn go() {}"),
            (
                "main.moss",
                """import "./ops.moss" as ops;
fn task();
functor F: -> task { use ops::go; bind task=go; }
assume Base {
  use ops::{Item, go as run};
  fn check(x: Item) { run(); }
}
fn main() { bind F; task(); }
""",
            ),
        ],
        "",
    )


def test_local_use_of_module_and_detached_method():
    accepts(
        [
            ("ops.moss", "type T; assume T { fn .read(): T; }"),
            ("index.moss", 'import "./ops.moss" as ops;'),
            (
                "main.moss",
                """import "./index.moss" as idx;
fn main() {}
use idx::ops::T;
assume T {
  use idx::ops as local;
  use .local::read as .get;
  assume T.get { fn f(x: T): T { x.get() } }
}
""",
            ),
        ],
        "",
    )


def test_local_use_rejects_unused_bad_selections_and_conflicts():
    for body, code, phase in [
        ("use a::missing;", "!C ", ORACLE_FRONT_END),
        ("use missing::go;", "!D ", ORACLE_FRONT_END),
        ("use a::go; use b::go;", "!E ", ORACLE_REJECTED),
    ]:
        rejects(
            [
                ("a.moss", "fn go() {}"),
                ("b.moss", "fn go() {}"),
                ("main.moss", 'import "./a.moss" as a; import "./b.moss" as b; fn main() {' + body + "}"),
            ],
            code,
            phase,
        )


def test_local_use_never_escapes_or_reexports():
    for body in ["go(); use ops::go;", "{ use ops::go; }; go();"]:
        rejects(
            [("ops.moss", "fn go() {}"), ("main.moss", 'import "./ops.moss" as ops; fn main() {' + body + "}")],
            "?B ",
        )
    rejects(
        [
            ("ops.moss", "fn go() {}"),
            ("lib.moss", 'import "./ops.moss" as ops; assume Base { use ops::go; fn f() { go(); } }'),
            ("main.moss", 'import "./lib.moss" as lib; use lib::go; fn main() {}'),
        ],
        "!C ",
        ORACLE_FRONT_END,
    )


def test_local_use_preserves_attached_method_fallback():
    accepts(
        [
            ("ops.moss", "fn .read();"),
            (
                "main.moss",
                """import "./ops.moss" as ops;
tag T;
fn T.read() {}
fn main() {
  use .ops::read;
  T.read();
}
""",
            ),
        ],
        "",
    )


def test_local_use_preserves_value_binders():
    accepts(
        [
            ("ops.moss", "fn x() {}"),
            (
                "main.moss",
                """import "./ops.moss" as ops;
fn test(x: ()) { use ops::x; let y = x; x(); }
fn main() { match () { x => { use ops::x; let y = x; x(); } }; }
""",
            ),
        ],
        "",
    )


def test_local_use_inside_a_closure_restores_the_enclosing_scope():
    accepts(
        [
            (
                "main.moss",
                """fn emit();
assume std::base::ReferenceBase {
  fn main() {
    bind StdBase;
    use letters::{H as letter, newline};
    putchar(letter);
    bind emit=()=>{ use letters::i as letter; putchar(letter); };
    emit();
    putchar(letter);
    putchar(newline);
  }
}
use std::char as letters;
""",
            ),
        ],
        "HiH\n",
    )


def test_local_use_does_not_permit_local_file_imports():
    for main in [
        'fn main() { import "./ops.moss" as ops; }',
        'assume Base { import "./ops.moss" use go; } fn main() {}',
        'fn main() {} import "./ops.moss" as ops;',
    ]:
        rejects([("ops.moss", "fn go() {}"), ("main.moss", main)], "!G ", ORACLE_FRONT_END)


def test_local_identities_survive_shadowing_assignment_and_capture():
    accepts(
        [
            (
                "main.moss",
                """fn emit();
assume std::base::ReferenceBase {
  fn main() {
    bind StdBase;
    var x = char::H;
    {
      var x = x;
      bind emit=()=>{ putchar(x); };
      x = char::i;
      emit();
      putchar(x);
    };
    putchar(x);
    putchar(char::newline);
  }
}
""",
            ),
        ],
        "HiH\n",
    )


def test_local_names_do_not_rename_fields_or_function_providers():
    accepts(
        [
            ("lib.moss", "fn target(); fn x() {} val item: ();"),
            (
                "main.moss",
                """import "./lib.moss" as lib;
use lib::{x, target, item};
tag Box { x: () };
fn go(x: ()) {
  bind target = x;
  bind item = x;
  target();
  let box = Box { x };
  match box { Box { x } => x }
}
fn main() { go(()); }
""",
            ),
        ],
        "",
    )


def test_simultaneous_parameters_cannot_shadow_one_another():
    for source in [
        "fn take(x: (), x: ()) {} fn main() { take((), ()); }",
        "fn take(a: (), b: ()); fn main() { bind take = (x, x) => (); take((), ()); }",
    ]:
        rejects([("main.moss", source)], "!A ")
