import std/[os, strformat, terminal]
import ./nap/nap

let version = "2.1.0"

# Expand ~ and normalize a user-supplied path without forcing relative display paths to be absolute
proc resolve_path(path: string): string =
  return normalizedPath(expandTilde(path))

# Parse a non-negative integer flag value with a clean error on invalid input
proc parse_non_negative_int(arg: NapArg, flag_name: string): int =
  try:
    result = arg.get_int
  except ValueError:
    stderr.writeLine(&"Error: {flag_name} must be a non-negative integer, got '{arg.value}'.")
    quit(1)

  if result < 0:
    stderr.writeLine(&"Error: {flag_name} must be a non-negative integer, got '{arg.value}'.")
    quit(1)

type Config* = ref object
  query*: string
  path*: string
  absolute*: bool
  exclude*: seq[string]
  case_insensitive*: bool
  piped*: bool
  clean*: bool
  highlight*: bool
  max_results*: int
  context_before*: int
  context_after*: int
  no_spacing*: bool
  ignore_exact*: seq[string]
  ignore_contains*: seq[string]
  ignore_starts*: seq[string]
  ignore_ends*: seq[string]
  ignore_defaults*: bool
  only_files*: bool

var conf*: Config

proc get_config*() =
  let
    query = add_arg(name="query", kind="argument", required=true, help="Text query to match")
    path = add_arg(name="path", kind="value", value=".", help="Path to a file or directory", alt="p")
    absolute = add_arg(name="absolute", kind="flag", help="Show full paths", alt="a")
    exclude = add_arg(name="exclude", kind="value", multiple=true, help="Exclude paths that contain this string", alt="e")
    case_insensitive = add_arg(name="case-insensitive", kind="flag", help="Perform a case insensitive search", alt="i")
    clean = add_arg(name="clean", kind="flag", help="Print a clean list without formatting", alt="c")
    no_highlight = add_arg(name="no-highlight", kind="flag", help="Don't highlight matches", alt="h")
    max_results = add_arg(name="max-results", kind="value", value="100", help="Max results to show (0 for unlimited)", alt="m")
    context = add_arg(name="context", kind="value", value="0", help="Number of lines to show before and after matches", alt="C")
    context_before = add_arg(name="context-before", kind="value", value="0", help="Number of lines to show before", alt="B")
    context_after = add_arg(name="context-after", kind="value", value="0", help="Number of lines to show after", alt="A")
    no_spacing = add_arg(name="no-spacing", kind="flag", help="Don't add spacing between items", alt="s")
    ignore_exact = add_arg(name="ignore-exact", kind="value", multiple=true, help="Add ignore-component-rule (exact)")
    ignore_contains = add_arg(name="ignore-contains", kind="value", multiple=true, help="Add ignore-component-rule (contains)")
    ignore_starts = add_arg(name="ignore-starts", kind="value", multiple=true, help="Add ignore-component-rule (starts with)")
    ignore_ends = add_arg(name="ignore-ends", kind="value", multiple=true, help="Add ignore-component-rule (ends with)")
    no_ignore_defaults = add_arg(name="no-ignore-defaults", kind="flag", help="Don't use the default ignore-component-rules")
    only_files = add_arg(name="only-files", kind="flag", help="Only show the file names and the number of matches")

  add_header("Search content of files recursively")
  add_header(&"Version: {version}")
  add_note("Git Repo: https://github.com/madprops/goldie")
  parse_args()

  if query.value.len == 0:
    stderr.writeLine("Error: query cannot be empty.")
    quit(1)

  let
    ctx = parse_non_negative_int(context, "--context")
    ctx_before = parse_non_negative_int(context_before, "--context-before")
    ctx_after = parse_non_negative_int(context_after, "--context-after")
    max_res = parse_non_negative_int(max_results, "--max-results")

  conf = Config(
    path: resolve_path(path.value),
    piped: not isatty(stdout),
    query: query.value,
    absolute: absolute.used,
    exclude: exclude.values,
    case_insensitive: case_insensitive.used,
    clean: clean.used,
    highlight: not no_highlight.used,
    max_results: max_res,
    context_before: max(ctx, ctx_before),
    context_after: max(ctx, ctx_after),
    no_spacing: no_spacing.used,
    ignore_exact: ignore_exact.values,
    ignore_contains: ignore_contains.values,
    ignore_starts: ignore_starts.values,
    ignore_ends: ignore_ends.values,
    ignore_defaults: not no_ignore_defaults.used,
    only_files: only_files.used,
  )
