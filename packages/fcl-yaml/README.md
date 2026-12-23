# fcl-yaml: YAML 1.2.2 for Free Pascal

This is the `fcl-yaml` package of FPC trunk (`packages/fcl-yaml`, imported at commit `ac20aef0`),
upgraded to a complete YAML 1.2.2 implementation with a writer and comment round-tripping.

## What is in the box

| Unit             | Purpose                                                                                |
|------------------|----------------------------------------------------------------------------------------|
| `fpyaml.scanner` | Tokenizer for YAML 1.2.2. Also records comments and blank lines.                         |
| `fpyaml.events`  | **New.** Pull parser producing events (stream/document/mapping/sequence/scalar/alias). |
| `fpyaml.parser`  | Builds the data tree from the events. Resolves scalars with the core schema.           |
| `fpyaml.data`    | The data tree: `TYAMLStream`, `TYAMLDocument`, `TYAMLMapping`, `TYAMLSequence`, `TYAMLScalar`. |
| `fpyaml.writer`  | **New.** Writes a data tree as YAML text, preserving comments and formatting.          |
| `fpyaml.json`    | YAML to JSON (`YamlToJSON`) and JSON to YAML (`JSONToYAML`, new).                      |
| `fpyaml.path`    | **New.** JSONPath (RFC 9535) queries on the data tree. `fpyaml.iregexp` is its regular expression (I-Regexp, RFC 9485). |
| `fpyaml.types`   | Basic types and the core schema functions.                                             |

## Conformance

Checked against the [YAML test suite](https://github.com/yaml/yaml-test-suite) (data release 2022-01-17)
with `tests/yamltestsuite.pp`:

| Check       | What is verified                                                            | Result    |
|-------------|-----------------------------------------------------------------------------|-----------|
| `events`    | Parser events equal `test.event`; all invalid inputs are rejected           | 402 / 402 |
| `json`      | Data converted to JSON equals `in.json`                                     | 279 / 279 |
| `roundtrip` | parse, write, parse again gives the same events                             | 308 / 308 |
| `stable`    | Writing the re-parsed output gives identical text                           | 308 / 308 |

JSONPath: 753 / 753 cases of the RFC 9535 compliance test suite (`yamlpathsuite`, see JSONPath below).

### YAML 1.3

YAML 1.2.2 (2021-10-01) is the latest published specification. YAML 1.3 exists only as a working
draft (`main-1.3` branch of [yaml-spec](https://github.com/yaml/yaml-spec), last changed 2022-02) that
renames and reorders the grammar productions without changing the language. All 131 examples of that
draft parse (or are rejected) as the draft says, and a `%YAML 1.3` directive is accepted and kept.
The six open RFCs for 1.3 (no empty keys, `---` required between documents, restricted anchor names,
at most 8 spaces of indentation, stream-level directives, newline-separated flow documents) are
proposals that contradict 1.2.2 and the test suite, and are not implemented, with one exception
that only adds something: see JSON Lines below.

### JSON Lines

With the parser option `ypoFlowDocumentsByNewline` (`TYAMLEventParser.FlowDocumentsByNewline`), a document
that is a flow collection may be followed by another one on a later line without a `---` marker.
This is not YAML 1.2 (it is RFC-0006 of the 1.3 proposals), so it is off by default. It reads JSON Lines /
NDJSON files of objects and arrays, one document per line:

```pascal
Y:=YAMLFromFile('app.log.jsonl',[ypoFlowDocumentsByNewline]);
for I:=0 to Y.DocumentCount-1 do
  Writeln((Y.Documents[I][0] as TYAMLMapping).Find('msg').AsString);
```

Lines that are bare scalars (`42`, `"text"`) are not separate documents. The writer always puts `---`
between documents. For very large logs, use `TYAMLEventParser` to avoid building the whole tree.
JSON writes a character outside the BMP as a surrogate pair (two `\u` escapes): in double-quoted scalars
these are always accepted and combined to one character.


### Merge keys

YAML 1.1 has merge keys (`<<: *base`, from the [merge type](https://yaml.org/type/merge.html), a working draft
that never became part of a YAML specification). YAML 1.2 has no such thing: `<<` is an ordinary string key, so it
is off by default. With the parser option `ypoMergeKeys` it works as in YAML 1.1:

```pascal
Y:=YAMLFromString('base: &b {a: 1, b: 2}'#10'm:'#10'  <<: *b'#10'  a: 10'#10,[ypoMergeKeys]);
// m is {a: 10, b: 2}
```

- The value is a mapping, or a sequence of mappings. Keys in the mapping itself win, wherever the `<<` is; of
  several merged mappings, the earlier one wins. Anything else, and a second `<<` in one mapping, is an error.
- Only a plain `<<` (or one tagged `!!merge`) is a merge key: `"<<"`, `'<<'` and `!!str <<` are ordinary keys.
- The `<<` pair stays in the tree (`TYAMLMapping.IsMergeKey[I]`), and the pairs it added are marked
  `Merged[I]`. `Find`, iteration and `YamlToJSON` see the merged keys; `YamlToJSON` does not write the `<<` pair.
- The writer writes `<<: *b` again and leaves out the merged pairs as long as they are what the merge gives.
  A merged value that was changed in code is written as a key of its own, which wins when the text is read again.

### YAML 1.1 scalars

In YAML 1.2 `yes`, `on`, `0b1010` and `1_000` are strings, and `0777` is the decimal 777. With the parser
option `ypoYAML11Scalars` plain scalars are resolved as in YAML 1.1:

| Text                                    | Resolved as                                   |
|-----------------------------------------|-----------------------------------------------|
| `yes Yes YES on On ON` / `no ... off ...` | boolean true / false                        |
| `0b1010`, `-0b11`                        | integer (10, -3)                              |
| `0777`                                   | integer, octal (511); `08` is a string        |
| `1_000`, `0x_FF`, `-0xFF`                | integer (1000, 255, -255)                     |
| `1_000.5`                                | float                                         |

The text of the scalar is kept, so a document is written back as it was (`yes` stays `yes`); `AsBoolean`,
`AsInteger`, `AsInt64`, `AsDouble` and the JSON conversion understand it (`TYAMLScalar.YAML11` marks such a scalar,
`CoreValue` is the value in 1.2 notation). Quoted and tagged scalars are not affected. Not supported: `y`/`n`
(ambiguous), sexagesimal numbers (`1:30`). A string created in code, such as `'yes'`, is still written plain
if its tag is `!!str`: set its `Kind` to a quoted style when a YAML 1.1 reader must see a string.

### JSONPath

`fpyaml.path` runs JSONPath queries ([RFC 9535](https://www.rfc-editor.org/rfc/rfc9535)) on the data tree:

```pascal
uses fpyaml.path;

R:=YAMLPathSelect(Y,'$.store.book[?@.price < 10].title');   // Y: stream, document or any node
try
  for I:=0 to R.Count-1 do
    Writeln(R[I].AsString);
finally
  R.Free;
end;
```

`YAMLPathSelect(aRoot,aQuery,True)` also gives the normalized path of each node (`R.Paths[I]`, like
`$['store']['book'][0]`). `TYAMLPathQuery` parses a query once for many documents; `YAMLPathFirst` returns the
first node or `Nil`. A query that is not valid JSONPath raises `EYAMLPath`.

All selectors are supported: names, `*`, indexes, slices, `..`, filters with `&&` `||` `!` and comparisons, and the
functions `length`, `count`, `match`, `search` and `value`. `match` and `search` take I-Regexp (RFC 9485,
unit `fpyaml.iregexp`; it runs as a state machine, so a hostile pattern cannot take exponential time). The
result is checked with the [JSONPath compliance test suite](https://github.com/jsonpath-standard/jsonpath-compliance-test-suite)
(753 of 753 cases, with normalized paths, and every invalid query is rejected): `yamlpathsuite cts.json`.

The nodes in a result are the nodes of the tree, not copies: change them in place, and write the tree. The result
does not own them, so the tree must outlive it. How YAML data is seen by a query:

- The data is what `YamlToJSON` would make of it: the core schema decides what is a number, boolean, null or string
  (also with `ypoYAML11Scalars`), other tags (timestamps) are strings. Numbers compare by value, `1 == 1.0`.
- A mapping key is matched by its text, a null key by `null`: `$['1']` finds the key `1`. A key that is not a
  scalar cannot be named, but its value is visited by `*` and `..` (its path shows `?` for the key).
- With `ypoMergeKeys`, the merged pairs are members and the `<<` pair is not.
- The root is the single value of a stream or document: a stream with several documents raises `EYAMLPath`.
  Query one document of it instead (`Y.Document[1]`).
- An alias is a copy, so a query sees it as a node of its own, in each place.

## Reading

```pascal
uses fpyaml.data, fpyaml.parser;

var
  Y : TYAMLStream;
  M : TYAMLMapping;
begin
  Y:=YAMLFromFile('config.yaml');          // or YAMLFromString / YAMLFromStream / TYAMLParser
  try
    M:=Y.Document[0][0] as TYAMLMapping;     // Document[] raises EListError if there is no such document
    Writeln(M.Find('name').AsString);
    Writeln(M.Find('port').AsInteger);
  finally
    Y.Free;
  end;
end;
```

Plain scalars are typed with the YAML 1.2 core schema: `null ~`, `true false`, integers (`12`, `0x1F`, `0o17`),
floats (`1.5`, `1e3`, `.inf`, `.nan`). Everything else, and every quoted scalar, is a string.
YAML 1.1 values such as `yes`, `no`, `on` are strings (unless `ypoYAML11Scalars` is set, see above).

For large inputs, `TYAMLEventParser` (unit `fpyaml.events`) reads events without building a tree.

`AsInteger` and `AsInt64` raise `EConvertError` for an integer that does not fit (`0xFFFFFFFFFFFFFFFF`).
A decimal integer that does not fit in 64 bits is typed as a float.

### Untrusted input

- The input must be valid UTF-8 and may only contain the characters YAML allows: control characters
  (a NUL byte, for example), UTF-16 surrogates and overlong encodings are errors, with line and column.
- `MaxDepth` (default 1000, on `TYAMLParser` and `TYAMLEventParser`) limits the nesting of collections,
  so that deeply nested input (`[[[[...`) is an error and not a stack overflow.
- `MaxAliasNodes` (default 1,000,000) limits the number of nodes created by expanding aliases ("billion laughs").
- An alias to a node that contains the alias (`&a [*a]`) is an error: aliases are copies, the data is a tree.
- Scanning takes linear time, also for long implicit keys in flow collections.
- A stream is read until its end: its size does not need to be known (pipes, sockets).

`YamlToJSON` raises `EConvertError` for what JSON cannot represent: `.inf`, `.nan`, duplicate keys,
collections as keys, and a null key. `YamlToJSON(Data,[yjoNullKeys])` writes a null key as `"null"`.

## Writing, and keeping comments

```pascal
uses fpyaml.data, fpyaml.parser, fpyaml.writer;

Y:=YAMLFromFile('config.yaml');
try
  M:=Y.Document[0][0] as TYAMLMapping;
  (M.Find('name') as TYAMLScalar).Value:='new name';
  M.Add('added',True).Comments.Inline:='set by the tool';
  YAMLToFile(Y,'config.yaml');             // or YAMLToString / TYAMLWriter
finally
  Y.Free;
end;
```

What survives a read/write cycle:

- comments: before a node, at the end of a line (in their original column), after the last item of a collection
- blank lines
- scalar notation: plain, single and double quoted (including the escapes used), literal `|`, folded `>`
- block and flow collections, the indentation of every block collection and block scalar
- anchors, aliases, tags, `%YAML` and `%TAG` directives, `---` and `...` markers
- other directives (`%FOO bar`): they mean nothing in YAML 1.2, but are kept in `TYAMLDocument.ReservedDirectives`
- the line break of the file (LF, CRLF or CR; the first one found is used for the whole text) and a
  byte order mark: `TYAMLStream.LineBreak` and `TYAMLStream.ByteOrderMark`. A file that was UTF-16 or
  UTF-32 is written as UTF-8. `TYAMLWriter.LineBreak` overrides the line break.

Every node has a `Comments` property (`Before`, `Inline`, `After`), so comments can also be added,
changed or removed in code.

The parser option `ypoSkipComments` (`TYAMLParser.Options`) leaves comments and blank lines out of the data tree, for
example when only the values matter. The comments are then lost when the tree is written again.

A scalar that cannot be written in the requested notation is written in one that can (`'123'` for the
string 123, `"\a"` for control characters, and so on), and tags are percent-encoded where needed.
Assigning `Value` re-types a plain scalar (`8080` to `auto` gives a string, not an integer with a wrong tag).
The one thing that cannot be repaired is an anchor name with spaces or flow indicators: that raises `EYAMLWriter`.

Where comments go when the original place cannot be kept:

- a comment at the end of a `%YAML` / `%TAG` line becomes a comment line before the directives;
- with two comments for one node (`[ # one` followed by `item, # two`), the first becomes a comment line;
- a comment line is indented like the node that follows it.

`tests/yamlfuzz.pp` checks that no comment is ever lost. What it still finds, a few times in 60,000 mutated
inputs, is text that changes layout once more when written a second time (blank lines and comments around
`? key` entries without a value). The data and the comments are the same in both.

Options: `ywoIgnoreSourceFormat` (normalize the layout), `ywoSkipComments`, `ywoIndentlessSequences`,
`ywoExplicitDocumentStart`, `ywoExplicitDocumentEnd`; `Indent` sets the indentation for new data.

Not preserved: spaces inside flow collections (`[ a ]` becomes `[a]`), trailing spaces, extra spaces
after `:` or `-`, the line breaks of multi-line plain and quoted scalars, and verbatim tags
(`!<tag:yaml.org,2002:str>` is written as `!!str`).

## Compatibility with FPC trunk

The defaults are those of FPC trunk where YAML 1.2.2 allows it. Of the 144 tests that trunk had, all but 8
assertions pass unchanged against this code (those 8 are listed below; the tests are adapted). The one program in the
tree that uses the package, `utils/openapi/openapi2pas`, only uses `TYAMLParser.Create`, `Parse`, `IsYamlFileName` and `YAMLtoJSON`.

Still as before, unless an option says otherwise:

- An empty document (`---` and nothing else) has no value (`Count` is 0). `ypoEmptyDocumentIsNull` gives it a
  null value, as the specification says. A comment on the empty node keeps the node.
- `YamlToJSON` raises an error for a null key; `yjoNullKeys` writes it as `"null"`.
- Plain scalars that look like a date or time are resolved to timestamps. `ypoNoTimestamps` turns that off (YAML 1.2
  core schema: they are strings).
- Only plain scalars are typed: `"123"` is a string. Trunk has this since 2026-12-10.

Differences, because the YAML 1.2.2 specification asks for them (no option):

- Invalid YAML that used to be accepted is an error (for example a missing comma in `[a [b]]`).
- An anchor or an alias at the end of the stream is valid: it is an anchor on an empty node (it used to be a scanner error).
- Token positions are consistently 1-based, also for the end of the stream and the end of a block; errors report
  line and column.
- An alias is still a copy of the anchored node, but now has `AliasOf` set, and is written as an alias
  again (as long as it is not changed).
- Sequences and mappings created by the parser have their default tag (`tag:yaml.org,2002:seq` / `map`).
- `TYAMLParser.MaxAliasNodes` (default 1,000,000) limits alias expansion ("billion laughs").
- Input that is not valid UTF-8 or contains characters that YAML does not allow is an error, as is
  nesting deeper than `MaxDepth` and a recursive alias. See "Untrusted input".
- `YamlToJSON` also raises an error for `.inf`, `.nan` and duplicate keys instead of producing invalid JSON.

API: the parser methods that worked on tokens (`ParseBlockMapping`, `ParseAnchor`, ...) are replaced by
methods that work on events (`ParseMapping`, `ParseSequence`, `ParseScalar`, `ParseAlias`). Code that
overrides or calls them has to be changed.

## Building and testing

Inside the FPC source tree, the package is built by `fpmake.pp` as before; it installs the sources of the examples, but does not build or run the tests. Stand-alone, with a compiler whose `fpc.cfg` finds the FCL packages (the tests need `fcl-fpcunit`):

```
mkdir lib
fpc -Mobjfpc -Sh -Fusrc -FUlib -FElib tests/testyaml.pp   # likewise the other programs in tests/ and examples/
lib/testyaml --all --format=plain
git clone -b data https://github.com/yaml/yaml-test-suite
lib/yamltestsuite yaml-test-suite
git clone https://github.com/jsonpath-standard/jsonpath-compliance-test-suite
lib/yamlpathsuite jsonpath-compliance-test-suite/cts.json
```

The commands are the same in cmd, PowerShell and sh; only the program names differ, because Windows needs a backslash and the extension in cmd (`lib\testyaml.exe`). Free Pascal does not create the output directory, hence the `mkdir`. The library itself needs no build step apart from this: the units in `src` are compiled with the programs that use them.

`tests/yamlfuzz.pp` is a mutation fuzzer: it mutates seed files (for example the test suite) and checks that
parsing never crashes, that written text parses back to the same data, that comments survive, and that
writing is stable. `yamlfuzz -n 40000 -s 1 -o failures yaml-test-suite` runs in a few seconds;
`-o` saves every failing input, the same `-s` seed reproduces the same inputs.

`yamlfuzz -j` also runs random JSONPath queries on every document, checks that the normalized path of each node selects exactly that node and that `$..*` finds every node. `yamlfuzz -m` also turns on `ypoMergeKeys`, adds merge key constructs to the seeds and mutations, and checks that
merged pairs agree with their source, that no key is both merged and explicit, and that the data (as JSON) is the
same after writing and reading again, with the keys in the same order. After a merged value was changed in code the
order of keys may differ (the changed pair is written as a key of its own, after the `<<`), so the keys are compared sorted.

`tests/diff/` holds an optional differential test against other implementations: `diff11.py scalars|merge`
compares `ypoYAML11Scalars` and `ypoMergeKeys` with PyYAML (YAML 1.1) on generated inputs, `diff11.py path` compares
JSONPath with `jsonpath-rfc9535`, the Python reference implementation. It runs only on request: build `tests/diff/ourjson.pp` like the other test programs (it is not part of fpmake), `pip install pyyaml jsonpath-rfc9535`, then `python tests/diff/diff11.py path 6000 1`.
Differences that are intended: sexagesimal numbers (`1:30`) are not supported, floats like `1e3` are accepted as in
YAML 1.2, and PyYAML does not accept `-.5`.

Add `-gh` to the `fpc` command line for a heaptrc build.
The code compiles with FPC trunk (3.3.1) and FPC 3.2.2.

Examples: `examples/yamlfmt.pp` (round-trip or normalize a file), `examples/dumpyaml.pp`, `examples/yaml2json.pp`.
