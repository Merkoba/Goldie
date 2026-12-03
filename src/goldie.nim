import std/[algorithm, atomics, cpuinfo, locks, monotimes, nre, os, strformat, strutils, terminal, times, unicode]
import config

when defined(posix):
  import std/posix

# C memchr for SIMD-accelerated byte scanning (NUL probe and newline search)
proc c_memchr(s: pointer, c: cint, n: csize_t): pointer {.importc: "memchr", header: "<string.h>".}

# Terminal ANSI Codes
let blue = ansi_foreground_color_code(fgBlue)
let green = ansi_foreground_color_code(fgGreen)
let yellow = ansi_foreground_color_code(fgYellow)
let reverse = ansi_style_code(styleReverse)
let bold = ansi_style_code(styleBright)
let reset = ansiResetCode

# Constants
const max_line_length = 200
const binary_probe_size = 8192
const file_batch_size = 32

# Compile-time branchless ASCII lowercase lookup table
const lower_lut: array[256, uint8] = block:
  var t: array[256, uint8]

  for b in 0..255:
    t[b] = if b >= ord('A') and b <= ord('Z'): uint8(b + 32) else: uint8(b)

  t

type
  # Extra matched line belonging to a multiline regex match
  MatchedLine = object
    text: string
    number: int
    has_span: bool
    span_start: int
    span_end: int

  # Object for a match result line and its surrounding context
  Line = object
    text: string
    number: int
    has_span: bool
    span_start: int
    span_end: int
    extra_lines: seq[MatchedLine]
    context_above: seq[string]
    context_below: seq[string]

  # Object for per-file results
  Result = object
    path: string
    full_path: string
    match_count: int
    lines: seq[Line]

  # Immutable copy of search configuration shared read-only with worker threads
  SearchParams = object
    query: string
    absolute: bool
    exclude: seq[string]
    case_insensitive: bool
    max_results: int
    context_before: int
    context_after: int
    ignore_exact: seq[string]
    ignore_contains: seq[string]
    ignore_starts: seq[string]
    ignore_ends: seq[string]
    ignore_defaults: bool
    only_files: bool

  # Compiled query metadata (created per worker thread for PCRE JIT thread-safety)
  QuerySpec = object
    raw: string
    lower_query: string
    is_ascii: bool
    case_insensitive: bool
    use_regex: bool
    multiline_regex: bool
    ci_skip: array[256, int]
    ci_last_lower: uint8
    search_reg: Regex
    highlight_reg: Regex

  # Search output bundle
  SearchOutput = object
    results: seq[Result]
    hit_limit: bool

  # Display + full path pair for directory/file queue items
  PathPair = object
    display: string
    full: string

  # Shared work-stealing queue for parallel directory walking and file searching
  WorkPool = object
    lock: Lock
    cond: Cond
    dir_queue: seq[PathPair]
    file_batches: seq[seq[PathPair]]
    active_workers: int
    total_matches: Atomic[int]
    stop_flag: Atomic[bool]
    params: SearchParams

  WorkerArg = object
    pool: ptr WorkPool
    results: ptr seq[Result]

# Singular/plural helpers
proc result_string(n: int): string =
  return if n == 1: "result" else: "results"

proc match_string(n: int): string =
  return if n == 1: "match" else: "matches"

# SIMD byte scan via C memchr
proc has_nul_byte(data: pointer, length: int): bool {.inline.} =
  return length > 0 and c_memchr(data, 0, csize_t(length)) != nil

proc find_byte(text: string, ch: char, start: int): int {.inline.} =
  if start >= text.len:
    return -1

  let base = cast[uint](unsafeAddr text[0])
  let found = c_memchr(unsafeAddr text[start], cint(ord(ch)), csize_t(text.len - start))

  if found == nil:
    return -1

  return int(cast[uint](found) - base)

# Count '\n' bytes in text[from_pos..<to_pos] using SIMD memchr
proc count_newlines(text: string, from_pos: int, to_pos: int): int {.inline.} =
  var p = from_pos
  let base = cast[uint](unsafeAddr text[0])

  while p < to_pos:
    let found = c_memchr(unsafeAddr text[p], cint(ord('\n')), csize_t(to_pos - p))

    if found == nil:
      break

    inc(result)
    p = int(cast[uint](found) - base) + 1

# Find start byte index of the line containing pos
proc find_line_start(text: string, pos: int): int {.inline.} =
  var i = min(pos, text.len) - 1

  while i >= 0 and text[i] != '\n':
    dec(i)

  return i + 1

# Find end byte index ('\n' or text.len) of the line containing pos
proc find_line_end(text: string, pos: int): int {.inline.} =
  let nl = find_byte(text, '\n', pos)
  return if nl < 0: text.len else: nl

# Exclude a single trailing '\r' from a line slice for CRLF files
proc strip_cr_end(text: string, line_start: int, line_end: int): int {.inline.} =
  if line_end > line_start and text[line_end - 1] == '\r':
    return line_end - 1

  return line_end

# Check whether a string contains only ASCII bytes
proc is_ascii_string(s: string): bool =
  for c in s:
    if ord(c) >= 128:
      return false

  return true

# Fast Boyer-Moore-Horspool ASCII case-insensitive substring search (zero allocations)
proc find_ignore_case_ascii(haystack: string, spec: QuerySpec, start = 0): int =
  let nlen = spec.lower_query.len
  let hlen = haystack.len

  if nlen == 0:
    return start

  if start < 0 or nlen > hlen - start:
    return -1

  if nlen == 1:
    let lo = spec.lower_query[0]

    if lo >= 'a' and lo <= 'z':
      let hi = chr(ord(lo) - 32)

      for i in start..<hlen:
        let c = haystack[i]

        if c == lo or c == hi:
          return i

      return -1

    return find_byte(haystack, lo, start)

  let last = nlen - 1
  let last_lo = spec.ci_last_lower
  let limit = hlen - nlen
  var i = start

  while i <= limit:
    let tail_byte = ord(haystack[i + last])

    if lower_lut[tail_byte] == last_lo:
      var matched = true

      for j in 0..<last:
        if lower_lut[ord(haystack[i + j])] != ord(spec.lower_query[j]).uint8:
          matched = false
          break

      if matched:
        return i

    i += spec.ci_skip[tail_byte]

  return -1

# Case-insensitive search with fast BMH ASCII path and Unicode fallback
proc find_ignore_case(haystack: string, spec: QuerySpec, start = 0): int =
  if spec.is_ascii:
    return find_ignore_case_ascii(haystack, spec, start)

  let slice = if start > 0: haystack[start..^1] else: haystack
  let idx = unicode.toLower(slice).find(spec.lower_query)

  if idx < 0:
    return -1

  return min(start + idx, haystack.len - 1)

# Detect whether a regex pattern can intentionally match across line breaks
proc is_multiline_pattern(pattern: string): bool =
  var i = 0

  while i < pattern.len:
    let c = pattern[i]

    if c == '\n' or c == '\r':
      return true

    if c == '\\':
      # Count consecutive backslashes so escaped \\n is not mistaken for \n
      var slashes = 0

      while i < pattern.len and pattern[i] == '\\':
        inc(slashes)
        inc(i)

      if (slashes mod 2) == 1 and i < pattern.len:
        if pattern[i] in {'n', 'r', 'R', 'v'}:
          return true

      if i < pattern.len:
        inc(i)

      continue

    # Detect inline (?s) or (?is) dotall modifiers (ignoring negated ?-s)
    if c == '(' and i + 1 < pattern.len and pattern[i + 1] == '?':
      var j = i + 2
      var negated = false

      while j < pattern.len and pattern[j] in {'i', 'm', 's', 'x', 'U', 'J', '-'}:
        if pattern[j] == '-':
          negated = true
        elif pattern[j] == 's' and not negated:
          return true

        inc(j)

    inc(i)

  return false

# Compile user query into search and highlight specifications
proc compile_query(query: string, case_insensitive: bool): QuerySpec =
  result.raw = query
  result.case_insensitive = case_insensitive
  result.is_ascii = is_ascii_string(query)
  result.lower_query = if result.is_ascii: query.toLowerAscii() else: unicode.toLower(query)

  # Precompute Boyer-Moore-Horspool skip table for ASCII case-insensitive searches
  if result.is_ascii and result.lower_query.len > 0:
    let nlen = result.lower_query.len

    for b in 0..255:
      result.ci_skip[b] = nlen

    for j in 0..<(nlen - 1):
      let ch = result.lower_query[j]
      let shift = nlen - 1 - j
      result.ci_skip[ord(ch)] = shift

      if ch >= 'a' and ch <= 'z':
        result.ci_skip[ord(ch) - 32] = shift

    result.ci_last_lower = ord(result.lower_query[nlen - 1]).uint8

  if query.len > 2 and query.starts_with("/") and query.ends_with("/"):
    result.use_regex = true
    let pattern = query[1..^2]
    result.multiline_regex = is_multiline_pattern(pattern)
    let ci_prefix = if case_insensitive: "(?i)" else: ""
    let nl_prefix = if result.multiline_regex: "(?m)" else: "(*ANYCRLF)(?m)"

    try:
      result.search_reg = re(&"{nl_prefix}{ci_prefix}{pattern}")
      result.highlight_reg = re(&"{ci_prefix}{pattern}")
    except RegexError as err:
      stderr.writeLine(&"Error: invalid regex pattern '/{pattern}/': {err.msg}")
      quit(1)

# Check user-defined ignore rules against a single path component
proc check_ignore(c: string, params: SearchParams): bool =
  for e in params.ignore_exact:
    if c == e:
      return true

  for e in params.ignore_contains:
    if c.contains(e):
      return true

  for e in params.ignore_starts:
    if c.starts_with(e):
      return true

  for e in params.ignore_ends:
    if c.ends_with(e):
      return true

  return false

# Check default ignore rules against a single path component (ordered by cheapest checks first)
proc check_ignore_defaults(c: string, params: SearchParams): bool =
  if not params.ignore_defaults or c.len == 0:
    return false

  # Fast single-byte check for hidden files/directories
  if c[0] == '.':
    return true

  case c
  of "node_modules", "package-lock.json", "env", "venv", "build", "LICENSE", "LICENSE.md":
    return true
  else:
    discard

  # All remaining default rules contain a dot; skip them immediately if no dot is present
  if '.' notin c:
    return false

  return (
    c.contains("bundle.") or
    c.contains(".min.") or
    c.ends_with(".zip") or
    c.ends_with(".tar.gz") or
    c.ends_with(".js.map")
  )

# Check if a path component should be traversed/searched
proc valid_component(c: string, params: SearchParams): bool =
  return not (check_ignore_defaults(c, params) or check_ignore(c, params))

# Check if a relative path matches any --exclude rule
proc is_excluded_path(rel_path: string, params: SearchParams): bool =
  for e in params.exclude:
    if rel_path.contains(e):
      return true

  return false

# Step backwards to a valid UTF-8 codepoint boundary (<= idx)
proc utf8_floor(s: string, idx: int): int =
  result = min(max(idx, 0), s.len)

  while result > 0 and result < s.len and (ord(s[result]) and 0xC0) == 0x80:
    dec(result)

# Step forwards to a valid UTF-8 codepoint boundary (>= idx)
proc utf8_ceil(s: string, idx: int): int =
  result = min(max(idx, 0), s.len)

  while result < s.len and (ord(s[result]) and 0xC0) == 0x80:
    inc(result)

# Clean and UTF-8-safely truncate a line, centering around match_pos if it would be cut off.
# Returns the cleaned string and the byte shift to translate original line offsets into cleaned offsets.
proc clean_line(text: string, preserve_indent: bool, match_pos = -1): (string, int) =
  var leading_removed = 0
  var trimmed: string

  if preserve_indent:
    trimmed = text.strip(leading = false)
  else:
    while leading_removed < text.len and text[leading_removed] in Whitespace:
      inc(leading_removed)

    trimmed = text[leading_removed..^1].strip(leading = false)

  if trimmed.len <= max_line_length:
    return (trimmed, -leading_removed)

  let adj_match = if match_pos >= 0: max(0, match_pos - leading_removed) else: -1

  # If the match starts near or past the truncation cutoff, show a centered window around it
  if adj_match >= max_line_length - 20:
    let raw_start = max(0, adj_match - 40)
    let win_start = utf8_ceil(trimmed, raw_start)
    let win_end = utf8_floor(trimmed, min(trimmed.len, win_start + max_line_length))
    let prefix = if win_start > 0: "..." else: ""
    let suffix = if win_end < trimmed.len: "..." else: ""
    let cleaned = prefix & trimmed[win_start..<win_end] & suffix
    let shift = prefix.len - leading_removed - win_start
    return (cleaned, shift)

  let cut = utf8_floor(trimmed, max_line_length)
  return (trimmed[0..<cut].strip(leading = false), -leading_removed)

# Read a regular text file into a reusable buffer with a zero-alloc 8KB SIMD binary probe
when defined(posix):
  proc read_text_file(full_path: string, buf: var string): bool =
    let fd = posix.open(full_path.cstring, O_RDONLY or O_NONBLOCK)

    if fd < 0:
      return false

    defer:
      discard posix.close(fd)

    var st: Stat

    if fstat(fd, st) != 0:
      return false

    if not S_ISREG(st.st_mode) or st.st_size <= 0:
      return false

    let size = int(st.st_size)
    var probe: array[binary_probe_size, char]
    let first_want = min(size, binary_probe_size)
    var probe_len = 0

    while probe_len < first_want:
      let n = posix.read(fd, addr probe[probe_len], first_want - probe_len)

      if n <= 0:
        if n < 0 and errno == EINTR:
          continue

        break

      probe_len += n

    if probe_len <= 0:
      return false

    # Reject binary files before allocating/resizing the full file buffer
    if has_nul_byte(addr probe[0], probe_len):
      return false

    buf.setLenUninit(size)
    copyMem(addr buf[0], addr probe[0], probe_len)
    var total_read = probe_len

    while total_read < size:
      let n = posix.read(fd, addr buf[total_read], size - total_read)

      if n <= 0:
        if n < 0 and errno == EINTR:
          continue

        break

      total_read += n

    if total_read != size:
      buf.setLen(total_read)

    return total_read > 0
else:
  proc read_text_file(full_path: string, buf: var string): bool =
    var info: FileInfo

    try:
      info = get_file_info(full_path, followSymlink = true)
    except OSError:
      return false

    if info.kind != pcFile or info.size <= 0:
      return false

    var f: File

    try:
      f = open(full_path, fmRead)
    except IOError, OSError:
      return false

    defer:
      f.close()

    var probe: array[binary_probe_size, char]
    let want = min(info.size, binary_probe_size.BiggestInt).int
    var probe_len = 0

    try:
      probe_len = f.readBuffer(addr probe[0], want)
    except IOError, OSError:
      return false

    if probe_len <= 0 or has_nul_byte(addr probe[0], probe_len):
      return false

    buf.setLenUninit(probe_len)
    copyMem(addr buf[0], addr probe[0], probe_len)

    if probe_len == binary_probe_size or probe_len.BiggestInt < info.size:
      try:
        buf.add(f.readAll())
      except IOError, OSError:
        return false

    return buf.len > 0

# Extract context lines directly above line_start without splitting the whole file
proc extract_context_above(text: string, line_start: int, count: int, preserve_indent: bool): seq[string] =
  if count <= 0 or line_start <= 0:
    return @[]

  var cur_end = line_start

  for _ in 0..<count:
    if cur_end <= 0:
      break

    let prev_nl = cur_end - 1
    let prev_start = find_line_start(text, prev_nl)
    let clean_end = strip_cr_end(text, prev_start, prev_nl)
    result.add(clean_line(text[prev_start..<clean_end], preserve_indent)[0])
    cur_end = prev_start

  result.reverse()

# Extract context lines directly below line_end without splitting the whole file
proc extract_context_below(text: string, line_end: int, count: int, preserve_indent: bool): seq[string] =
  if count <= 0 or line_end >= text.len:
    return @[]

  var cur_start = line_end + 1

  for _ in 0..<count:
    if cur_start >= text.len:
      break

    let next_nl = find_line_end(text, cur_start)
    let clean_end = strip_cr_end(text, cur_start, next_nl)
    result.add(clean_line(text[cur_start..<clean_end], preserve_indent)[0])

    if next_nl >= text.len:
      break

    cur_start = next_nl + 1

# Find the next single-line match starting at pos
proc find_next_match(text: string, spec: QuerySpec, pos: int): int {.inline.} =
  if spec.use_regex:
    try:
      let m = nre.find(text, spec.search_reg, start = pos)

      if m.isSome:
        return m.get().matchBounds.a

      return -1
    except RegexError:
      return -1
  elif spec.case_insensitive:
    return find_ignore_case(text, spec, pos)
  else:
    return text.find(spec.raw, pos)

# Search a single file in one pass without splitting non-matching lines.
# Returns (matched, res, hit_limit).
proc search_file(display_path: string, full_path: string, spec: QuerySpec, params: SearchParams,
    buf: var string, max_local: int): (bool, Result, bool) =
  if not read_text_file(full_path, buf):
    return (false, Result(), false)

  let preserve_indent = params.context_before > 0 or params.context_after > 0
  let out_path = if params.absolute: full_path else: display_path
  var lines: seq[Line]
  var match_count = 0
  var hit_limit = false

  if spec.use_regex and spec.multiline_regex:
    # Normalize CRLF only for multiline regexes when a CR byte is actually present
    let has_cr = c_memchr(unsafeAddr buf[0], cint(ord('\r')), csize_t(buf.len)) != nil
    let text = if has_cr: buf.replace("\r\n", "\n") else: buf

    var cur_line_num = 1
    var counted_until = 0

    try:
      for m in nre.findIter(text, spec.search_reg):
        let bounds = m.matchBounds
        let start_byte = bounds.a

        if start_byte >= text.len and text.len > 0 and text[^1] == '\n':
          break

        inc(match_count)

        if not params.only_files:
          let end_byte = if bounds.b >= bounds.a: bounds.b else: bounds.a
          let first_start = find_line_start(text, start_byte)
          let first_end = find_line_end(text, first_start)
          cur_line_num += count_newlines(text, counted_until, first_start)
          counted_until = first_start

          let raw_span_start = max(start_byte, first_start) - first_start
          let raw_span_end = if bounds.b >= bounds.a: min(end_byte + 1, first_end) - first_start else: raw_span_start
          let (cleaned_first, shift_first) = clean_line(text[first_start..<first_end], preserve_indent, raw_span_start)
          let adj_start = max(0, min(cleaned_first.len, raw_span_start + shift_first))
          let adj_end = max(adj_start, min(cleaned_first.len, raw_span_end + shift_first))
          var last_end = first_end
          var extra: seq[MatchedLine]
          var extra_num = cur_line_num

          # Attach any additional lines covered by this multiline match
          var ls = first_end + 1

          while ls <= end_byte and ls < text.len:
            inc(extra_num)
            let le = find_line_end(text, ls)
            let k_raw_start = max(start_byte, ls) - ls
            let k_raw_end = if bounds.b >= bounds.a: min(end_byte + 1, le) - ls else: k_raw_start
            let (k_cleaned, k_shift) = clean_line(text[ls..<le], preserve_indent, k_raw_start)
            let k_adj_start = max(0, min(k_cleaned.len, k_raw_start + k_shift))
            let k_adj_end = max(k_adj_start, min(k_cleaned.len, k_raw_end + k_shift))

            extra.add(MatchedLine(
              text: k_cleaned,
              number: extra_num,
              has_span: k_adj_end > k_adj_start,
              span_start: k_adj_start,
              span_end: k_adj_end,
            ))

            last_end = le

            if le >= text.len or le >= end_byte:
              break

            ls = le + 1

          lines.add(Line(
            text: cleaned_first,
            number: cur_line_num,
            has_span: adj_end > adj_start,
            span_start: adj_start,
            span_end: adj_end,
            extra_lines: extra,
            context_above: extract_context_above(text, first_start, params.context_before, preserve_indent),
            context_below: extract_context_below(text, last_end, params.context_after, preserve_indent),
          ))

        if max_local > 0 and match_count >= max_local:
          hit_limit = true
          break
    except RegexError:
      return (false, Result(), false)
  else:
    var pos = 0
    var line_num = 1
    var counted_until = 0

    while pos < buf.len:
      let match_pos = find_next_match(buf, spec, pos)

      if match_pos < 0:
        break

      if match_pos >= buf.len and buf.len > 0 and buf[^1] == '\n':
        break

      let line_end = find_line_end(buf, match_pos)
      inc(match_count)

      if not params.only_files:
        let line_start = find_line_start(buf, match_pos)
        let clean_end = strip_cr_end(buf, line_start, line_end)
        line_num += count_newlines(buf, counted_until, line_start)
        counted_until = line_start
        let rel_match = min(match_pos - line_start, clean_end - line_start)
        let (cleaned_text, _) = clean_line(buf[line_start..<clean_end], preserve_indent, rel_match)

        lines.add(Line(
          text: cleaned_text,
          number: line_num,
          has_span: false,
          extra_lines: @[],
          context_above: extract_context_above(buf, line_start, params.context_before, preserve_indent),
          context_below: extract_context_below(buf, line_end, params.context_after, preserve_indent),
        ))

      if max_local > 0 and match_count >= max_local:
        hit_limit = true
        break

      if line_end >= buf.len:
        break

      pos = line_end + 1

  if match_count == 0:
    return (false, Result(), false)

  return (true, Result(path: out_path, full_path: full_path, match_count: match_count, lines: lines), hit_limit)

# Process a batch of files on a worker thread, stopping early when max_results is reached
proc process_file_batch(files: seq[PathPair], pool: ptr WorkPool, spec: QuerySpec,
    buf: var string, local_results: var seq[Result]) =
  let max_res = pool.params.max_results

  for item in files:
    if pool.stop_flag.load(moRelaxed):
      return

    var remaining = 0

    if max_res > 0:
      let cur = pool.total_matches.load(moRelaxed)

      if cur >= max_res:
        pool.stop_flag.store(true, moRelaxed)
        acquire(pool.lock)
        broadcast(pool.cond)
        release(pool.lock)
        return

      remaining = max_res - cur

    let (matched, res, _) = search_file(item.display, item.full, spec, pool.params, buf, remaining)

    if matched:
      let added = res.match_count
      local_results.add(res)

      if max_res > 0:
        let new_total = pool.total_matches.fetchAdd(added, moRelaxed) + added

        if new_total >= max_res:
          pool.stop_flag.store(true, moRelaxed)
          acquire(pool.lock)
          broadcast(pool.cond)
          release(pool.lock)
          return

# Worker thread entry point for parallel directory walking and file searching
proc search_worker(arg: WorkerArg) {.thread.} =
  let pool = arg.pool
  let spec = compile_query(pool.params.query, pool.params.case_insensitive)
  var buf = newStringOfCap(65536)
  var local_results: seq[Result]

  while true:
    acquire(pool.lock)

    while pool.file_batches.len == 0 and pool.dir_queue.len == 0 and
        pool.active_workers > 0 and not pool.stop_flag.load(moRelaxed):
      wait(pool.cond, pool.lock)

    if pool.stop_flag.load(moRelaxed):
      release(pool.lock)
      break

    var got_batch = false
    var batch: seq[PathPair]
    var dir_item: PathPair

    if pool.file_batches.len > 0:
      batch = move(pool.file_batches[^1])
      pool.file_batches.setLen(pool.file_batches.len - 1)
      got_batch = true
      inc(pool.active_workers)
    elif pool.dir_queue.len > 0:
      dir_item = move(pool.dir_queue[^1])
      pool.dir_queue.setLen(pool.dir_queue.len - 1)
      inc(pool.active_workers)
    else:
      release(pool.lock)
      break

    release(pool.lock)

    if got_batch:
      process_file_batch(batch, pool, spec, buf, local_results)
    else:
      var subdirs: seq[PathPair]
      var files: seq[PathPair]

      try:
        for kind, name in walkDir(dir_item.full, relative = true):
          if not valid_component(name, pool.params):
            continue

          let rel_path = if dir_item.display.len == 0: name else: joinPath(dir_item.display, name)

          if is_excluded_path(rel_path, pool.params):
            continue

          let child_full = joinPath(dir_item.full, name)

          if kind == pcDir:
            subdirs.add(PathPair(display: rel_path, full: child_full))
          elif kind in {pcFile, pcLinkToFile}:
            files.add(PathPair(display: rel_path, full: child_full))
      except OSError:
        discard

      # Push discovered subdirectories and overflow file batches so idle workers pick them up immediately
      let has_overflow = files.len > file_batch_size

      if subdirs.len > 0 or has_overflow:
        acquire(pool.lock)

        for sd in subdirs.mitems:
          pool.dir_queue.add(move(sd))

        if has_overflow:
          var idx = file_batch_size

          while idx < files.len:
            let chunk_end = min(idx + file_batch_size, files.len)
            pool.file_batches.add(files[idx..<chunk_end])
            idx = chunk_end

          files.setLen(file_batch_size)

        broadcast(pool.cond)
        release(pool.lock)

      if files.len > 0:
        process_file_batch(files, pool, spec, buf, local_results)

    acquire(pool.lock)
    dec(pool.active_workers)

    if pool.active_workers == 0 and pool.dir_queue.len == 0 and pool.file_batches.len == 0:
      broadcast(pool.cond)

    release(pool.lock)

  arg.results[] = move(local_results)

# Build immutable SearchParams snapshot from global config
proc make_search_params(): SearchParams =
  return SearchParams(
    query: conf.query,
    absolute: conf.absolute,
    exclude: conf.exclude,
    case_insensitive: conf.case_insensitive,
    max_results: conf.max_results,
    context_before: conf.context_before,
    context_after: conf.context_after,
    ignore_exact: conf.ignore_exact,
    ignore_contains: conf.ignore_contains,
    ignore_starts: conf.ignore_starts,
    ignore_ends: conf.ignore_ends,
    ignore_defaults: conf.ignore_defaults,
    only_files: conf.only_files,
  )

# Find files recursively and collect matching results
proc get_results(spec: QuerySpec): SearchOutput =
  let params = make_search_params()
  let base_abs = normalizedPath(absolutePath(conf.path))

  if file_exists(conf.path):
    var buf = newStringOfCap(65536)
    let (matched, res, hit_limit) = search_file(conf.path, base_abs, spec, params, buf, params.max_results)

    if matched:
      return SearchOutput(results: @[res], hit_limit: hit_limit)

    return SearchOutput(results: @[], hit_limit: false)

  if not dir_exists(conf.path):
    stderr.writeLine(&"Error: path not found: {conf.path}")
    quit(1)

  var pool: WorkPool
  initLock(pool.lock)
  initCond(pool.cond)
  pool.params = params
  pool.dir_queue = @[PathPair(display: "", full: base_abs)]
  pool.total_matches.store(0, moRelaxed)
  pool.stop_flag.store(false, moRelaxed)

  defer:
    deinitCond(pool.cond)
    deinitLock(pool.lock)

  let num_workers = max(1, min(countProcessors(), 8))
  var threads = newSeq[Thread[WorkerArg]](num_workers)
  var per_worker = newSeq[seq[Result]](num_workers)

  for w in 0..<num_workers:
    createThread(threads[w], search_worker, WorkerArg(pool: addr pool, results: addr per_worker[w]))

  joinThreads(threads)

  var all_results: seq[Result]

  for w in 0..<num_workers:
    for r in per_worker[w].mitems:
      all_results.add(move(r))

  # Sort matched files deterministically by path
  all_results.sort(proc(a, b: Result): int = cmp(a.path, b.path))

  # Enforce exact max_results cap if concurrent workers overshot slightly
  var hit_limit = pool.stop_flag.load(moRelaxed)

  if params.max_results > 0:
    var kept: seq[Result]
    var total = 0

    for r in all_results.mitems:
      if total >= params.max_results:
        hit_limit = true
        break

      let remaining = params.max_results - total

      if r.match_count > remaining:
        hit_limit = true
        r.match_count = remaining

        if not params.only_files and r.lines.len > remaining:
          r.lines.setLen(remaining)

      total += r.match_count
      kept.add(move(r))

    if total >= params.max_results:
      hit_limit = true

    all_results = move(kept)

  return SearchOutput(results: all_results, hit_limit: hit_limit)

# Highlight all literal occurrences without invoking PCRE
proc highlight_literal(text: string, spec: QuerySpec): string =
  if spec.raw.len == 0:
    return text

  # Use rune-level matching for non-ASCII case-insensitive queries so byte-length changes never split UTF-8
  if spec.case_insensitive and not spec.is_ascii:
    let needle_runes = toRunes(spec.lower_query)

    if needle_runes.len == 0:
      return text

    var
      rune_starts: seq[int]
      lower_runes: seq[Rune]
      byte_pos = 0

    while byte_pos < text.len:
      var r: Rune
      let rlen = runeLenAt(text, byte_pos)
      fastRuneAt(text, byte_pos, r, doInc = true)
      rune_starts.add(byte_pos - rlen)
      lower_runes.add(unicode.toLower(r))

    rune_starts.add(text.len)
    var ri = 0
    var last_byte = 0

    while ri + needle_runes.len <= lower_runes.len:
      var matched = true

      for k in 0..<needle_runes.len:
        if lower_runes[ri + k] != needle_runes[k]:
          matched = false
          break

      if matched:
        let s_byte = rune_starts[ri]
        let e_byte = rune_starts[ri + needle_runes.len]

        if s_byte > last_byte:
          result.add(text[last_byte..<s_byte])

        result.add(reverse)
        result.add(text[s_byte..<e_byte])
        result.add(reset)
        last_byte = e_byte
        ri += needle_runes.len
      else:
        inc(ri)

    if last_byte < text.len:
      result.add(text[last_byte..^1])

    return result

  var pos = 0

  while pos < text.len:
    let idx = if spec.case_insensitive:
      find_ignore_case_ascii(text, spec, pos)
    else:
      text.find(spec.raw, pos)

    if idx < 0:
      result.add(text[pos..^1])
      break

    if idx > pos:
      result.add(text[pos..<idx])

    let match_end = min(text.len, idx + spec.raw.len)
    result.add(reverse)
    result.add(text[idx..<match_end])
    result.add(reset)
    pos = match_end

# Highlight a known byte span on a line (used for multiline regex matches)
proc highlight_span(text: string, span_start: int, span_end: int): string =
  if span_end <= span_start or span_start < 0 or span_start >= text.len:
    return text

  let safe_end = min(span_end, text.len)
  return text[0..<span_start] & reverse & text[span_start..<safe_end] & reset & text[safe_end..^1]

# Highlight matches in a line using either literal scan or PCRE regex
proc highlight_text(text: string, spec: QuerySpec): string =
  if not spec.use_regex:
    return highlight_literal(text, spec)

  try:
    return nre.replace(text, spec.highlight_reg, proc(r: string): string =
      if r.len == 0:
        return r

      return &"{reverse}{r}{reset}"
    )
  except RegexError:
    return text

# Encode a local absolute filesystem path as a file:// URI
proc file_uri(full_path: string): string =
  var p = full_path

  when defined(windows):
    p = p.replace('\\', '/')

    if p.len > 0 and p[0] != '/':
      p = "/" & p

  result = newStringOfCap(p.len + 16)
  result.add("file://")

  for i, c in p:
    let is_win_drive_colon = when defined(windows): i == 2 and c == ':' else: false

    if c in {'A'..'Z', 'a'..'z', '0'..'9', '-', '.', '_', '~', '/'} or is_win_drive_colon:
      result.add(c)
    else:
      result.add('%')
      result.add(toHex(ord(c), 2))

# Wrap text in an OSC 8 terminal hyperlink pointing to a local file
proc file_hyperlink(full_path: string, text: string): string =
  return &"\x1b]8;;{file_uri(full_path)}\x1b\\{text}\x1b]8;;\x1b\\"

# Format the search results into printable lines
proc format_results(output: SearchOutput, spec: QuerySpec, duration: float): seq[string] =
  let format = not conf.piped and not conf.clean
  var counter = 0
  var lines: seq[string] = @[]

  proc space() =
    if not conf.no_spacing:
      lines.add("")

  for r in output.results:
    # Print header
    let header = if format:
      file_hyperlink(r.full_path, &"{bold}{green}{r.path}{reset}")
    else:
      r.path

    space()
    lines.add(header)
    counter += r.match_count

    if conf.only_files:
      lines.add(&"{r.match_count} {match_string(r.match_count)}")
      continue

    # Print lines
    for line in r.lines:
      let padding = repeat(" ", ($line.number).len)

      if line.context_above.len > 0:
        space()

        for item in line.context_above:
          if format:
            let text = if conf.highlight and not spec.multiline_regex: highlight_text(item, spec) else: item
            lines.add(&"{blue}>>{reset}{padding}{text}")
          else:
            lines.add(&">>{padding}{item}")

      if format:
        let text = if not conf.highlight:
          line.text
        elif line.has_span:
          highlight_span(line.text, line.span_start, line.span_end)
        elif not spec.multiline_regex:
          highlight_text(line.text, spec)
        else:
          line.text

        lines.add(&"{yellow}{line.number}{reset}: {text}")
      else:
        lines.add(&"{line.number}: {line.text}")

      for extra in line.extra_lines:
        if format:
          let text = if not conf.highlight:
            extra.text
          elif extra.has_span:
            highlight_span(extra.text, extra.span_start, extra.span_end)
          else:
            extra.text

          lines.add(&"{yellow}{extra.number}{reset}: {text}")
        else:
          lines.add(&"{extra.number}: {extra.text}")

      if line.context_below.len > 0:
        let below_num = if line.extra_lines.len > 0: line.extra_lines[^1].number else: line.number
        let below_padding = repeat(" ", ($below_num).len)

        for item in line.context_below:
          if format:
            let text = if conf.highlight and not spec.multiline_regex: highlight_text(item, spec) else: item
            lines.add(&"{blue}>>{reset}{below_padding}{text}")
          else:
            lines.add(&">>{below_padding}{item}")

        space()

  let
    rs = result_string(counter)
    d = duration.format_float(ffDecimal, 2)

  if format:
    space()
    let limit_note = if output.hit_limit: &" (max results limit: {conf.max_results})" else: ""
    lines.add(&"{blue}Found {counter} {rs} in {d} ms{limit_note}{reset}")

  return lines

# Print formatted lines in a single buffered write, collapsing consecutive blank lines
proc print_results(lines: seq[string], outer_padding: bool) =
  var startx = 0
  var endx = len(lines) - 1

  while startx <= endx and lines[startx] == "":
    inc(startx)

  while endx >= startx and lines[endx] == "":
    dec(endx)

  if startx > endx:
    return

  var out_buf = newStringOfCap((endx - startx + 2) * 64)
  var spaced = false

  if outer_padding:
    out_buf.add('\n')

  for idx in startx..endx:
    let line = lines[idx]

    if line == "":
      if not spaced:
        out_buf.add('\n')
        spaced = true
    else:
      out_buf.add(line)
      out_buf.add('\n')
      spaced = false

  if outer_padding:
    out_buf.add('\n')

  stdout.write(out_buf)

# Main function
proc main() =
  get_config()
  let spec = compile_query(conf.query, conf.case_insensitive)

  let
    time_start = get_mono_time()
    output = get_results(spec)

  # If any result
  if output.results.len > 0:
    let
      time_end = get_mono_time()
      duration = time_end - time_start
      ms = duration.in_nano_seconds.float / 1_000_000
      format = not conf.piped and not conf.clean

    print_results(format_results(output, spec, ms), outer_padding = format and not conf.no_spacing)

# Starts here
when is_main_module:
  main()
