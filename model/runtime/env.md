# Environment variables (ENV)

Every environment variable morloc reads or sets, how its value is parsed,
and who may set it. The table is `morloc-runtime-types/src/env.rs`;
`env.tsv` beside this file is generated from it (name, kind, default,
namespace, doc) and is what the compiler, mim and the docs are checked
against.

### ENV-1 A variable's prefix names who sets it
Status: implemented
Checked by: every_variable_is_declared_once_under_its_namespace

`MORLOC_*` is a user setting, documented. `_MORLOC_*` is plumbing morloc
sets for its own children. `plumbing` is what the nexus sets for its pools
and the processes it starts; `ambient` is what mim or the compiler sets
for the compiler or its install and build helpers, and passes through the
nexus unchanged. `MORLOC_TEST_*` is read only by tests and
benchmarks. A setup script's inputs (`MORLOC_MODULE_*`, `MORLOC_PLANE_DIR`,
`MORLOC_EXPOSE_*_DIR`) keep the user prefix, since user scripts read them,
and are marked `script`. A name morloc no longer reads is marked `retired`
(ENV-11).

### ENV-2 Every variable is declared once, in one table
Status: implemented
Checked by: every_environment_variable_named_in_code_is_declared, an_environment_literal_is_found_with_or_without_its_underscore, the_model_lists_every_variable_in_the_table

Each variable has one entry in `env.rs`: name, kind, default, namespace
and a one-line doc. A string literal in the Rust, C, R, Python or Haskell
sources that names a variable the table does not declare fails the check.
Rust code outside the table names a variable through the table, never as a
literal; the C and R bindings read settings through libmorloc
(`morloc_trace_enabled`, `morloc_r_gc_budget_bytes`); the compiler's names
are in `Morloc.Env`, checked against `env.tsv`.

### ENV-3 A boolean takes four words each way
Status: implemented
Checked by: a_boolean_takes_four_words_each_way_in_any_case, an_unset_or_empty_boolean_is_its_default, any_other_boolean_is_an_error_naming_the_variable_and_value, the_eval_lock_is_waived_only_by_an_off_word

Unset or empty is the default. `1 true yes on` is true and `0 false no
off` is false, in any case. Any other value is an error naming the
variable, the value and the accepted words. A boolean is named for the
feature it turns on: no `NO_`, `SKIP_`, `DISABLE_`, `FORBID_` or
`ALLOW_NO_`.

### ENV-4 A size is an integer and a unit
Status: implemented
Checked by: a_size_takes_every_unit_in_any_case, a_size_rejects_fractions_signs_spaces_and_unknown_units, a_size_past_the_largest_count_is_an_error, a_size_variable_names_itself_and_keeps_its_bounds

Every variable whose name ends in `_BYTES`, and no other, is a size: a
decimal integer, at most one space, then an optional unit, in any case.
`B` (or none) is 1; `K`/`KiB`, `M`/`MiB`, `G`/`GiB`, `T`/`TiB` are powers
of 1024; `KB`, `MB`, `GB`, `TB` are powers of 1000. A fraction (with its
own message), a sign, a missing number, an unknown unit, any other space,
or a count past 2^64 - 1 is an error naming the variable and the value.

### ENV-5 Other integers are plain decimal within named bounds
Status: implemented
Checked by: an_integer_is_plain_decimal_within_its_bounds

A non-size integer carries its unit in its name (`_MS`) and is a plain
decimal integer: no sign, space or suffix. A value that does not parse or
lies outside the variable's bounds is an error naming the bound, never a
silent default.

### ENV-6 An empty path is unset, and each path concept has one resolver
Status: implemented
Checked by: an_empty_path_is_unset

An empty value is unset, for every kind. The morloc home is `MORLOC_HOME`,
else `~/.local/share/morloc`; the state root is `MORLOC_STATE`, else the
home; the temp base is `MORLOC_TMPDIR`, else `TMPDIR`, else `/tmp`; the
cache base is `MORLOC_CACHE_BASE`, else `$XDG_CACHE_HOME/morloc/cache`,
else `~/.cache/morloc/cache`. The runtime, the nexus and the build scripts
resolve each through `env.rs`; the compiler and the Python binding's build
apply the same rule.

### ENV-7 An enum takes its exact words; a topic list takes known topics
Status: implemented
Checked by: an_enum_takes_only_its_exact_words, a_topic_list_takes_known_topics_or_all

An enum value is one of its lowercase words exactly. `MORLOC_TRACE` is a
comma-separated list of topics (`packet`, `ipc`, `arrow`) or `all`. Any
other value is an error listing the words.

### ENV-8 A variable has one meaning
Status: implemented
Checked by: every_variable_is_declared_once_under_its_namespace

No variable is both a switch and a path, a number or a word, or has three
states. A number is turned off by 0 where off is meaningful
(`MORLOC_FORK_HEAP_PAD_BYTES`); a path that turns a feature on is set or
unset (`MORLOC_SHM_STATS_PATH`); linking binaries is `MORLOC_BIN_LINK`,
where to link them `MORLOC_BIN_LINK_DIR`; setting the temp base does not
keep packet files, `MORLOC_KEEP_FILE_PACKETS` does.

### ENV-9 The nexus checks the settings and cleans its children's environment
Status: implemented
Checked by: golden:env-hygiene, only_plumbing_and_the_token_are_kept_from_children

The nexus parses every user setting at startup and exits with the error
before it starts a pool. Before it starts any child it removes every
inherited `_MORLOC_*` but the `ambient` ones and the run it may join (`_MORLOC_RUN_DIR` with
`_MORLOC_RUN_PARENT_PID`, which run init keeps only when this process
descends from its publisher), and every secret (`MORLOC_MCP_TOKEN`); it
then sets its own `_MORLOC_*`. A process started some other way that reads
an invalid setting prints the error and exits with status 2.

### ENV-10 The shared variables carry a contract version
Status: implemented
Checked by: the_shared_variables_change_only_with_a_new_env_version

`morloc versions` reports `env_version`, "MAJOR.MINOR", for the user and
ambient variables, which the manager sets or reads. A new variable is a
MINOR bump; a rename, a removal or a change of kind is a MAJOR bump. The
manager refuses a compiler whose MAJOR differs from its own, or that
reports none. The table's `ENV_VERSION` is the same string as the compiler's
`envVersion`.

### ENV-11 A retired name is refused
Status: implemented
Checked by: a_retired_name_is_an_error_naming_its_replacement

Every name morloc read before the table (ENV-2) and has since renamed or
removed is a `retired` entry, whose doc names its replacement or says it
was removed. Setting one to a non-empty value is an error naming it and its
replacement: the nexus reports it at startup with the user settings
(ENV-9), and the compiler at the start of every subcommand but `versions`,
before it reads anything else. A retired name is never read, so a manager
or script that still sets one fails instead of being silently ignored.

### ENV-12 A manager names the contract it speaks
Status: implemented
Checked by: a_manager_must_name_this_env_version

A manager that starts the compiler or a program sets `_MORLOC_ENV_CONTRACT`
to the env_version MAJOR it speaks (ENV-10). When it is set, the compiler
(at the point of ENV-11) and the nexus (at startup) refuse a value other
than their own MAJOR, with an error naming both versions and the side to
upgrade. When `_MORLOC_ENV` is set and `_MORLOC_ENV_CONTRACT` is not, the
manager does not speak the contract, and both refuse to run.
