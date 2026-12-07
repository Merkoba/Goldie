# Minimal PCRE2 (8-bit) binding covering what goldie needs.
# Linked at build time against libpcre2-8 (no runtime dlopen).
# Mirrors the old std/nre defaults: byte mode (no UTF), JIT when available.

{.passL: "-lpcre2-8".}

type
  Pcre2Code = object
  Pcre2MatchData = object

  # Compiled pattern. Plain object so it can be shared read-only across threads.
  # Patterns live for the whole program run, so the code is never freed.
  Regex* = object
    code: ptr Pcre2Code
    crlf_newline: bool

  RegexError* = object of CatchableError

const
  PCRE2_ANCHORED = 0x80000000'u32
  PCRE2_NOTEMPTY_ATSTART = 0x00000008'u32
  PCRE2_JIT_COMPLETE = 0x00000001'u32
  PCRE2_INFO_NEWLINE = 20'u32
  PCRE2_NEWLINE_CRLF = 3'u32
  PCRE2_NEWLINE_ANY = 4'u32
  PCRE2_NEWLINE_ANYCRLF = 5'u32
  PCRE2_ERROR_NOMATCH = -1.cint

proc pcre2_compile(pattern: cstring, length: csize_t, options: uint32, errorcode: ptr cint,
    erroroffset: ptr csize_t, ccontext: pointer): ptr Pcre2Code {.importc: "pcre2_compile_8", cdecl.}
proc pcre2_jit_compile(code: ptr Pcre2Code, options: uint32): cint {.importc: "pcre2_jit_compile_8", cdecl.}
proc pcre2_pattern_info(code: ptr Pcre2Code, what: uint32, where: pointer): cint {.importc: "pcre2_pattern_info_8", cdecl.}
proc pcre2_match_data_create(ovecsize: uint32, gcontext: pointer): ptr Pcre2MatchData {.importc: "pcre2_match_data_create_8", cdecl.}
proc pcre2_match(code: ptr Pcre2Code, subject: cstring, length: csize_t, startoffset: csize_t, options: uint32,
    match_data: ptr Pcre2MatchData, mcontext: pointer): cint {.importc: "pcre2_match_8", cdecl.}
proc pcre2_get_ovector_pointer(match_data: ptr Pcre2MatchData): ptr UncheckedArray[csize_t] {.importc: "pcre2_get_ovector_pointer_8", cdecl.}
proc pcre2_get_error_message(errorcode: cint, buffer: cstring, bufflen: csize_t): cint {.importc: "pcre2_get_error_message_8", cdecl.}

proc error_message(code: cint): string =
  var buf: array[256, char]
  discard pcre2_get_error_message(code, cast[cstring](addr buf[0]), csize_t(buf.len))
  $cast[cstring](addr buf[0])

# Compile a pattern (inline options like (?i), (?m), (*ANYCRLF) are supported)
proc re*(pattern: string): Regex =
  var errcode: cint
  var erroffset: csize_t
  let code = pcre2_compile(cstring(pattern), csize_t(pattern.len), 0, addr errcode, addr erroffset, nil)

  if code == nil:
    raise newException(RegexError, error_message(errcode))

  # JIT failure is not fatal; pcre2_match falls back to the interpreter
  discard pcre2_jit_compile(code, PCRE2_JIT_COMPLETE)

  var nl: uint32
  discard pcre2_pattern_info(code, PCRE2_INFO_NEWLINE, addr nl)
  Regex(code: code, crlf_newline: nl in [PCRE2_NEWLINE_CRLF, PCRE2_NEWLINE_ANY, PCRE2_NEWLINE_ANYCRLF])

# One match data block per thread, only the whole-match pair is needed
var tl_match_data {.threadvar.}: ptr Pcre2MatchData

proc match_data(): ptr Pcre2MatchData {.inline.} =
  if tl_match_data == nil:
    tl_match_data = pcre2_match_data_create(1, nil)

  tl_match_data

# Run one match attempt. Returns the half-open span, or (-1, -1) when there is no match.
proc exec(text: string, reg: Regex, start: int, options: uint32): (int, int) =
  let md = match_data()
  let rc = pcre2_match(reg.code, cstring(text), csize_t(text.len), csize_t(start), options, md, nil)

  # rc == 0 means the ovector was too small for captures; the whole match is still set
  if rc >= 0:
    let ov = pcre2_get_ovector_pointer(md)
    return (int(ov[0]), int(ov[1]))

  if rc == PCRE2_ERROR_NOMATCH:
    return (-1, -1)

  raise newException(RegexError, error_message(rc))

# Find the first match at or after start. Returns the half-open span, or (-1, -1).
proc find_span*(text: string, reg: Regex, start = 0): (int, int) =
  if start > text.len:
    return (-1, -1)

  exec(text, reg, start, 0)

# Iterate over all non-overlapping matches as half-open spans (pcre2demo semantics for empty matches)
iterator find_spans*(text: string, reg: Regex): (int, int) =
  var offset = 0
  var options = 0'u32

  while offset <= text.len:
    let (a, b) = exec(text, reg, offset, options)

    if a < 0:
      if options == 0:
        break

      # Empty match could not be extended here; step past one char (or a CRLF pair)
      options = 0

      if reg.crlf_newline and offset + 1 < text.len and text[offset] == '\r' and text[offset + 1] == '\n':
        offset += 2
      else:
        offset += 1

      continue

    yield (a, b)
    offset = b
    options = if a == b: PCRE2_NOTEMPTY_ATSTART or PCRE2_ANCHORED else: 0'u32

# Replace every match with the result of sub(matched_text)
proc replace*(text: string, reg: Regex, sub: proc (m: string): string): string =
  var last = 0

  for (a, b) in find_spans(text, reg):
    result.add(text[last ..< a])
    result.add(sub(text[a ..< b]))
    last = b

  result.add(text[last ..< text.len])
