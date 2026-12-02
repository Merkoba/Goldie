import std/[algorithm, os, strutils, strformat, terminal, times, monotimes, nre, unicode]
import config

# Terminal ANSI Codes
let blue = ansi_foreground_color_code(fgBlue)
let green = ansi_foreground_color_code(fgGreen)
let yellow = ansi_foreground_color_code(fgYellow)
let reverse = ansi_style_code(styleReverse)
let bold = ansi_style_code(styleBright)
let reset = ansiResetCode

# Other constants
const max_line_length = 200
const binary_probe_size = 8192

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
    lines: seq[Line]

  # Compiled query metadata shared between search and highlighting
  QuerySpec = object
    raw: string
    lower_query: string
    is_ascii: bool
    case_insensitive: bool
    use_regex: bool
    multiline_regex: bool
    search_reg: Regex
    highlight_reg: Regex

  # Search output bundle
  SearchOutput = object
    results: seq[Result]
    hit_limit: bool

# Singular/plural helpers
proc result_string(n: int): string =
  return if n == 1: "result" else: "results"

proc match_string(n: int): string =
  return if n == 1: "match" else: "matches"

# Fast inline ASCII lowercasing without allocating strings
proc to_lower_ascii_char(c: char): char {.inline.} =
  if c >= 'A' and c <= 'Z':
    return chr(ord(c) + 32)

  return c

# Check whether a string contains only ASCII bytes
proc is_ascii_string(s: string): bool =
  for c in s:
    if ord(c) >= 128:
      return false

  return true

# Zero-allocation ASCII case-insensitive substring search
proc find_ignore_case_ascii(haystack: string, needle_lower: string, start = 0): int =
  let nlen = needle_lower.len
  let hlen = haystack.len

  if nlen == 0:
    return start

  if start < 0 or nlen > hlen - start:
    return -1

  let first = needle_lower[0]
  let limit = hlen - nlen

  for i in start..limit:
    if to_lower_ascii_char(haystack[i]) == first:
      var matched = true

      for j in 1..<nlen:
        if to_lower_ascii_char(haystack[i + j]) != needle_lower[j]:
          matched = false
          break

      if matched:
        return i

  return -1

# Case-insensitive search with fast ASCII path and Unicode fallback
proc find_ignore_case(haystack: string, spec: QuerySpec, start = 0): int =
  if spec.is_ascii:
    return find_ignore_case_ascii(haystack, spec.lower_query, start)

  let slice = if start > 0: haystack[start..^1] else: haystack
  let idx = unicode.toLower(slice).find(spec.lower_query)

  if idx < 0:
    return -1

  return start + idx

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

  if query.len > 2 and query.starts_with("/") and query.ends_with("/"):
    result.use_regex = true
    let pattern = query[1..^2]
    result.multiline_regex = is_multiline_pattern(pattern)
    let ci_prefix = if case_insensitive: "(?i)" else: ""

    try:
      result.search_reg = re(&"(?m){ci_prefix}{pattern}")
      result.highlight_reg = re(&"{ci_prefix}{pattern}")
    except RegexError as err:
      stderr.writeLine(&"Error: invalid regex pattern '/{pattern}/': {err.msg}")
      quit(1)

# Check user-defined ignore rules against a single path component
proc check_ignore(c: string): bool =
  for e in conf.ignore_exact:
    if c == e:
      return true

  for e in conf.ignore_contains:
    if c.contains(e):
      return true

  for e in conf.ignore_starts:
    if c.starts_with(e):
      return true

  for e in conf.ignore_ends:
    if c.ends_with(e):
      return true

  return false

# Check default ignore rules against a single path component
proc check_ignore_defaults(c: string): bool =
  if not conf.ignore_defaults:
    return false

  return (
    # Exact
    c == "node_modules" or
    c == "package-lock.json" or
    c == "env" or
    c == "venv" or
    c == "build" or
    c == "LICENSE" or
    c == "LICENSE.md" or
    # Contains
    c.contains("bundle.") or
    c.contains(".min.") or
    # Starts
    c.starts_with(".") or
    # Ends
    c.ends_with(".zip") or
    c.ends_with(".tar.gz") or
    c.ends_with(".js.map")
  )

# Check if a path component should be traversed/searched
proc valid_component(c: string): bool =
  return not (check_ignore(c) or check_ignore_defaults(c))

# Check if a relative path matches any --exclude rule
proc is_excluded_path(rel_path: string): bool =
  for e in conf.exclude:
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
proc clean_line(text: string, match_pos = -1): (string, int) =
  let preserve_indent = conf.context_before > 0 or conf.context_after > 0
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

# Open a regular file once, reject binary files via an 8KB NUL-byte probe, and return its text
proc read_text_file(full_path: string): (bool, string) =
  var info: FileInfo

  try:
    info = get_file_info(full_path, followSymlink = true)
  except OSError:
    return (false, "")

  if info.kind != pcFile or info.size <= 0:
    return (false, "")

  var f: File

  try:
    f = open(full_path, fmRead)
  except IOError, OSError:
    return (false, "")

  defer:
    f.close()

  var probe: array[binary_probe_size, char]
  let want = min(info.size, binary_probe_size.BiggestInt).int
  var probe_len = 0

  try:
    probe_len = f.readBuffer(addr probe[0], want)
  except IOError, OSError:
    return (false, "")

  if probe_len <= 0:
    return (false, "")

  # Treat files containing NUL bytes in the initial probe as binary
  for i in 0..<probe_len:
    if probe[i] == '\0':
      return (false, "")

  var text = newString(probe_len)
  copyMem(addr text[0], addr probe[0], probe_len)

  if probe_len == binary_probe_size or probe_len.BiggestInt < info.size:
    try:
      text.add(f.readAll())
    except IOError, OSError:
      return (false, "")

  return (true, text)

# Build line start byte offsets and individual lines from LF-normalized text
proc split_lines_with_offsets(text: string): (seq[string], seq[int]) =
  var lines: seq[string]
  var starts: seq[int]
  var pos = 0

  while pos <= text.len:
    if pos == text.len:
      # Do not emit a phantom trailing empty line after a final newline
      if text.len > 0 and text[^1] == '\n':
        break

      starts.add(pos)
      lines.add("")
      break

    let nl = text.find('\n', pos)

    if nl < 0:
      starts.add(pos)
      lines.add(text[pos..^1])
      break

    starts.add(pos)
    lines.add(text[pos..<nl])
    pos = nl + 1

  return (lines, starts)

# Binary search the 0-based line index containing a byte offset
proc find_line_for_offset(starts: seq[int], offset: int): int =
  var lo = 0
  var hi = starts.high

  while lo < hi:
    let mid = (lo + hi + 1) div 2

    if starts[mid] <= offset:
      lo = mid
    else:
      hi = mid - 1

  return lo

# Collect cleaned context lines above and below a line range
proc collect_context(all_lines: seq[string], start_line: int, end_line: int): (seq[string], seq[string]) =
  var above: seq[string]
  var below: seq[string]

  if conf.context_before > 0:
    let first = max(0, start_line - conf.context_before)

    for j in first..<start_line:
      above.add(clean_line(all_lines[j])[0])

  if conf.context_after > 0:
    let last = min(all_lines.high, end_line + conf.context_after)

    for j in (end_line + 1)..last:
      below.add(clean_line(all_lines[j])[0])

  return (above, below)

# Check if a whole file can possibly match before splitting it into lines
proc file_might_match(text: string, spec: QuerySpec): bool =
  if spec.use_regex:
    try:
      return nre.find(text, spec.search_reg).isSome
    except RegexError:
      return false
  elif spec.case_insensitive:
    return find_ignore_case(text, spec) >= 0
  else:
    return spec.raw in text

# Find files recursively and collect matching results
proc get_results(spec: QuerySpec): SearchOutput =
  var
    all_results: seq[Result]
    counter = 0
    hit_limit = false

  proc limit_reached(): bool =
    return conf.max_results > 0 and counter >= conf.max_results

  # Search a single file and return true if max_results has been reached
  proc check_file(display_path: string, full_path: string): bool =
    let (ok, raw_text) = read_text_file(full_path)

    if not ok:
      return false

    # Normalize CRLF only when carriage returns are present
    let text = if '\r' in raw_text: raw_text.replace("\r\n", "\n") else: raw_text

    # Fast whole-file pre-filter skips non-matching files without splitting lines
    if not file_might_match(text, spec):
      return false

    var lines: seq[Line]
    let out_path = if conf.absolute: full_path else: display_path

    proc flush_results() =
      if lines.len > 0:
        all_results.add(Result(path: out_path, lines: lines))

    if spec.use_regex and spec.multiline_regex:
      let (all_lines, line_starts) = split_lines_with_offsets(text)

      if all_lines.len == 0:
        return false

      try:
        for m in nre.findIter(text, spec.search_reg):
          let bounds = m.matchBounds
          let start_byte = bounds.a
          let end_byte = if bounds.b >= bounds.a: bounds.b else: bounds.a
          let start_line = min(find_line_for_offset(line_starts, start_byte), all_lines.high)
          let end_line = min(find_line_for_offset(line_starts, end_byte), all_lines.high)
          let first_start = line_starts[start_line]
          let first_end = first_start + all_lines[start_line].len
          let raw_span_start = max(start_byte, first_start) - first_start
          let raw_span_end = if bounds.b >= bounds.a: min(end_byte + 1, first_end) - first_start else: raw_span_start
          let (cleaned_first, shift_first) = clean_line(all_lines[start_line], raw_span_start)
          let adj_start = max(0, min(cleaned_first.len, raw_span_start + shift_first))
          let adj_end = max(adj_start, min(cleaned_first.len, raw_span_end + shift_first))
          let (above, below) = collect_context(all_lines, start_line, end_line)

          var the_line = Line(
            text: cleaned_first,
            number: start_line + 1,
            has_span: adj_end > adj_start,
            span_start: adj_start,
            span_end: adj_end,
            extra_lines: @[],
            context_above: above,
            context_below: below,
          )

          # Attach any additional lines covered by this multiline match
          for k in (start_line + 1)..end_line:
            let k_start = line_starts[k]
            let k_end = k_start + all_lines[k].len
            let k_raw_start = max(start_byte, k_start) - k_start
            let k_raw_end = if bounds.b >= bounds.a: min(end_byte + 1, k_end) - k_start else: k_raw_start
            let (k_cleaned, k_shift) = clean_line(all_lines[k], k_raw_start)
            let k_adj_start = max(0, min(k_cleaned.len, k_raw_start + k_shift))
            let k_adj_end = max(k_adj_start, min(k_cleaned.len, k_raw_end + k_shift))

            the_line.extra_lines.add(MatchedLine(
              text: k_cleaned,
              number: k + 1,
              has_span: k_adj_end > k_adj_start,
              span_start: k_adj_start,
              span_end: k_adj_end,
            ))

          counter += 1
          lines.add(the_line)

          if limit_reached():
            hit_limit = true
            flush_results()
            return true
      except RegexError:
        return false
    else:
      let (all_lines, _) = split_lines_with_offsets(text)

      for i, line in all_lines.pairs():
        var match_pos = -1

        if spec.use_regex:
          try:
            let m = nre.find(line, spec.highlight_reg)

            if m.isSome:
              match_pos = m.get().matchBounds.a
          except RegexError:
            continue
        elif spec.case_insensitive:
          match_pos = find_ignore_case(line, spec)
        else:
          match_pos = line.find(spec.raw)

        if match_pos >= 0:
          counter += 1
          let (cleaned_text, _) = clean_line(line, match_pos)
          let (above, below) = collect_context(all_lines, i, i)

          lines.add(Line(
            text: cleaned_text,
            number: i + 1,
            has_span: false,
            extra_lines: @[],
            context_above: above,
            context_below: below,
          ))

          if limit_reached():
            hit_limit = true
            flush_results()
            return true

    flush_results()
    return limit_reached()

  # Recursively walk directories while pruning ignored/excluded subtrees before entering them
  proc walk_dir_pruned(full_dir: string, rel_dir: string): bool =
    var entries: seq[tuple[kind: PathComponent, name: string]]

    try:
      for kind, name in walkDir(full_dir, relative = true):
        entries.add((kind, name))
    except OSError:
      return false

    entries.sort(proc(a, b: tuple[kind: PathComponent, name: string]): int = cmp(a.name, b.name))

    for entry in entries:
      if not valid_component(entry.name):
        continue

      let rel_path = if rel_dir.len == 0: entry.name else: joinPath(rel_dir, entry.name)

      if is_excluded_path(rel_path):
        continue

      let child_full = joinPath(full_dir, entry.name)

      if entry.kind == pcDir:
        if walk_dir_pruned(child_full, rel_path):
          return true
      elif entry.kind in {pcFile, pcLinkToFile}:
        if check_file(rel_path, child_full):
          return true

    return false

  let base_abs = absolutePath(conf.path)

  if file_exists(conf.path):
    discard check_file(conf.path, base_abs)
  elif dir_exists(conf.path):
    discard walk_dir_pruned(base_abs, "")
  else:
    stderr.writeLine(&"Error: path not found: {conf.path}")
    quit(1)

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
      find_ignore_case_ascii(text, spec.lower_query, pos)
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
      &"{bold}{green}{r.path}{reset}"
    else:
      r.path

    space()
    lines.add(header)
    counter += r.lines.len

    if conf.only_files:
      lines.add(&"{r.lines.len} {match_string(r.lines.len)}")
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

# Print formatted lines, collapsing consecutive blank lines
proc print_results(lines: seq[string], outer_padding: bool) =
  var startx = 0
  var endx = len(lines) - 1

  while startx <= endx and lines[startx] == "":
    inc(startx)

  while endx >= startx and lines[endx] == "":
    dec(endx)

  if startx > endx:
    return

  var spaced = false

  if outer_padding:
    echo ""

  for idx in startx..endx:
    let line = lines[idx]

    if line == "":
      if not spaced:
        echo line
        spaced = true
    else:
      echo line
      spaced = false

  if outer_padding:
    echo ""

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
