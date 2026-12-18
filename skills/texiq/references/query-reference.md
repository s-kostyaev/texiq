# `texiq` Query Reference

## Contents

- [Invocation and scopes](#invocation-and-scopes)
- [Selectors](#selectors)
- [Pipeline expressions](#pipeline-expressions)
- [Common fields](#common-fields)
- [Search and output](#search-and-output)
- [Diagnostics and exit status](#diagnostics-and-exit-status)
- [Recipes](#recipes)

## Invocation and Scopes

```text
texiq [OPTIONS] [SCOPE] [QUERY]
```

- Omit `SCOPE`, or use `dir` or `(dir)Top`, for the merged Info catalog.
- Use an Info manual id such as `bash`, `texinfo`, or a subdirectory id like
  `emacs-29/org` to resolve under the effective Info path.
- Use an explicit main-file path starting with `/`, `./`, or `../` for a manual
  outside the effective Info path.

Options:

```text
-d, --directory DIR       prepend an Info search directory; repeatable
--strict                  fail when parse or resolution coverage is incomplete
--format text|json|jsonl  choose the renderer
--raw-output              emit a scalar text string without framing
--max-results N           cap rendered items recursively (trees, lists, entries); default 50
--all-results             disable the rendering cap
--emacs                   prepend active Emacs Info-directory-list (headless --alternate-editor=false)
```

Precedence is repeated `-d` directories, then active Emacs directories when
`--emacs` is present, then `INFOPATH`. A trailing separator in `INFOPATH`
appends platform defaults.

## Selectors

Catalog root:

```text
.summary
.tree([max_depth])
.categories
.entries
.manuals
.search(pattern)
```

Manual root:

```text
.summary
.tree([max_depth])
.nodes
.node(name)
.search(pattern)
.menus
.xrefs
.indices
.anchors
```

Node or node collection:

```text
.menus
.xrefs
.indices
.anchors
.text
```

Generic values:

```text
.field
.length       (collections and strings only)
[index]
[start:end]
```

Root selectors such as `.nodes`, `.node`, and `.search` are scope-checked before
evaluation (for example, `dir '.nodes'` and `texinfo '.categories'` fail at
typecheck). After an object stage whose field name matches a root selector (such
as `.summary | .nodes` or `.categories[0] | .entries`), the field is accessed on
that object. Indexing `.nodes[0]` yields a node, so `.nodes[0] | .text` is valid.

## Pipeline Expressions

```text
QUERY := STAGE ("|" STAGE)*
```

Supported collection stages:

```text
filter(PREDICATE)
map(EXPR)
```

Supported expression values and operators:

```text
strings, integers, booleans, null
== != < <= > >=
and or
contains(string, substring)
startswith(string, prefix)
endswith(string, suffix)
```

Examples:

```bash
texiq dir '.entries | filter(.category == "Programming") | map(.manual)'
texiq dir '.entries | filter(contains(.description, "compiler")) | map(.manual)'
texiq texinfo '.nodes | filter(startswith(.name, "Info")) | map(.name)'
texiq texinfo '.nodes[0:10] | map(.name)'
```

Postfix slicing belongs to a selector stage. Prefer
`.search("term")[0:10] | map(.node)` over attempting to slice after `map(...)`.

## Common Fields

Catalog entry:

```text
label manual node description category source_path precedence_rank line
```

Manual reference:

```text
name source_path precedence_rank
```

Node:

```text
manual name next prev up start_byte end_byte start_line end_line source_path
```

Search match:

```text
manual node source_path byte line column match snippet
```

Menu entry:

```text
label target description start_line end_line
```

Cross-reference:

```text
label target start_line end_line
```

Index entry:

```text
term target description start_line end_line
```

Anchor:

```text
name byte line
```

## Search and Output

Literal search is case-insensitive. Regex search uses slash delimiters and the
optional `i` flag:

```bash
texiq bash '.search("parameter expansion")[0:5]'
texiq bash '.search("/parameter[ -]expansion/i")[0:5]'
```

Catalog search scans the full text of registered, resolvable manuals. Results
are deterministic and include provenance and coordinates. Prefer `.entries`
when names and descriptions are enough.

JSON uses an envelope:

```json
{"schema_version":1,"data":[]}
```

When rendered output is capped by `--max-results` or the renderer byte budget
(including recursive `.tree` nodes, `.categories` entries, and summaries), JSON
adds `matched_total`, `returned`, `truncated`, and `hint`. JSONL emits versioned
data lines and a final metadata line when truncated. Text format appends a
truncation footer with a narrowing `Hint:`. Nested typed collections are not
mutated with sentinel objects. Individual search matches cap `match` at 256
UTF-8 bytes and `snippet` at 512 UTF-8 bytes on scalar boundaries.

## Diagnostics and Exit Status

```text
0  success, including an empty result
1  query or usage error (E_USAGE, E_QUERY_PARSE, E_QUERY_TYPECHECK, E_QUERY_TYPE,
   E_QUERY_FIELD, E_QUERY_FUNCTION, E_QUERY_INDEX, E_QUERY_SELECTOR,
   E_QUERY_ARGUMENT, E_QUERY_SCOPE, E_SEARCH_PATTERN, E_NODE_NOT_FOUND)
2  resolution, I/O, compression, Emacs client, or loader limit error
   (E_MANUAL_RESOLVE, E_IO_ERROR, E_LIMIT_EXCEEDED, E_CATALOG_EMPTY,
   E_EMACS_INFO, E_DIRECTORY_NOT_FOUND, E_DIR_FILE_NOT_FOUND)
3  parse or integrity coverage error (E_INFO_PARSE, W_INFO_PARSE,
   W_DIR_ENTRY_MALFORMED)
```

Diagnostics include a stable code and repair `Hint:`. Warnings in best-effort
mode mean the result may have incomplete coverage; `--strict` promotes
incomplete coverage to failure while preserving each warning's exit class (`2`
for resolution/I/O failures vs `3` for parse failures).

## Recipes

Discover candidate manuals without scanning their contents:

```bash
texiq dir '.entries | filter(contains(.description, "regular expression"))'
```

Search all registered manuals and retain evidence coordinates:

```bash
texiq --format json dir '.search("remote debugging")[0:10]'
```

Inspect a manual graph before extracting text:

```bash
texiq bash '.tree(2)'
texiq bash '.nodes | filter(contains(.name, "Expansion")) | map(.name)'
```

Inspect structural entities for one node:

```bash
texiq texinfo '.node("Info Format Specification") | .menus'
texiq texinfo '.node("Info Format Specification") | .xrefs'
```

Extract exact text for downstream reasoning:

```bash
texiq --raw-output texinfo '.node("Info Format Specification") | .text'
```
