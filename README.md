# csv-protocol

CLOS CSV encode/decode for [cl-stack](https://github.com/egao1980/cl-stack) (RFC 4180 dialects). Implements [`serdes-protocol`](https://github.com/egao1980/serdes-protocol) `:csv` and `:tsv`.

OCI **0.3.0** — `ghcr.io/egao1980/cl-systems/csv-protocol:0.3.0`

**Cookbook:** [csv.md](https://github.com/egao1980/cl-stack/blob/main/docs/cookbooks/csv.md) · Brief: [csv-protocol.md](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/csv-protocol.md)

```lisp
(asdf:load-system "csv-protocol")   ; nick stack-csv; registers :csv / :tsv

(stack-csv:encode '(#("a" "b") #("1" "2")) :header nil)
(stack-csv:decode "name,age
alice,30")
;; ⇒ vector of hash-tables, string keys

(stack-csv:encode rows :dialect :excel-eu)
(stack-csv:encode rows :delimiter #\|)
(let ((csv-protocol:*csv-dialect* :tsv))
  (serdes-protocol:encode rows :format :csv))
(serdes-protocol:encode rows :format :tsv)
```

Dialects: `:rfc4180` (default), `:excel`, `:excel-tab` / `:tsv`, `:excel-eu` (`;`), `:unix`. Slots: `delimiter`, `quote-char`, `escape-char`, `double-quote`, `skip-initial-space`, `line-terminator`, `quoting` (`:minimal` / `:all` / `:nonnumeric` / `:none`), `formula-escape`.

Rows: hash-tables, alists and keyword plists are mappings (looked up by header name); vectors and other lists are positional. List rows are read as plists only when the first row is a mapping, so `(nil "c")` writes `,c`.

Both writers print finite floats as decimals with an optional `e` exponent.
Symbol values use their exact `symbol-name`, while symbol keys become lowercase
header names. `nil` writes an empty field. A single empty field needs quotes to
distinguish it from a blank line, so `:quoting :none` signals `csv-encode-error`
for that row. A literal escape character is doubled, including inside quotes.
With `:double-quote nil`, embedded quotes require an escape character.

`:quoting :nonnumeric` on decode turns unquoted integers (`-12`, `007`) into integers and decimals (`2.5`, `-.5`, `1.`, `1e3`) into double-floats, without the Lisp reader. Anything else, values outside the double range and fields over 4300 characters stay strings.

Formula injection ([OWASP](https://owasp.org/www-community/attacks/CSV_Injection)): `:formula-escape t` on `encode`, `make-csv-output-stream` or `make-csv-dialect` writes a non-numeric field that starts with `=` `+` `-` `@` Tab or CR as `'` plus the field, quoted. Off by default, so data round-trips unchanged.

```lisp
(stack-csv:encode '(("=HYPERLINK(\"http://x\")" -5)) :header nil :formula-escape t)
;; ⇒ "\"'=HYPERLINK(\"\"http://x\"\")\",-5\r\n"
```

## Reading rows

`decode`, `make-csv-input-stream` and `make-csv-event-parser` skip blank CR,
LF and CRLF records by default, even before a header. Quoted empty strings,
spaces, delimiters and newlines within quoted fields count as data.
Pass `:skip-blank-lines nil` to read a blank record as one empty field.

`:header nil` gives positional vectors. A header of `t` uses the first
record as keys. A list or vector supplies keys and leaves the first record
as data. Short rows omit missing keys. Before losing data, `decode`,
`serdes-protocol:stream-decode-value` and `serdes-protocol:parse-next-element`
signal a subclass of `csv-parse-error`. Read `csv-error-message` for details.

| Condition | `use-value` | `continue` |
|---|---|---|
| `csv-duplicate-header` when converted names repeat under `equal` | Give a list of header strings for this and subsequent rows | Keep the last value for each repeated key |
| `csv-long-row` when fields outnumber names | Give a replacement list of values for this row | Discard surplus fields for this row |

Replacements are checked again.

```lisp
(handler-bind ((stack-csv:csv-duplicate-header
                 (lambda (condition)
                   (use-value '("from" "to") condition))))
  (stack-csv:decode "city,city
Osaka,Kyoto"))
```

## Streams and events

Use `make-csv-input-stream` and `make-csv-output-stream` with
`serdes-protocol:stream-decode-value` and `serdes-protocol:stream-encode-value`
to read and write one complete record at a time. On an event parser,
`serdes-protocol:parse-next-event` returns `:header`, `:begin-row`, `:field`
and `:end-row` events, preserving duplicate names and surplus fields.

Both `make-csv-event-parser` and `serdes-protocol:make-event-parser` accept
`:max-string-length`. The default `nil` allows unlimited length. The limit
counts decoded characters per field, including headers, before numeric
conversion. Zero permits only empty fields. An overflow signals
`csv-parse-error` before any events for that record.

Use `serdes-protocol:with-event-parser` or call
`serdes-protocol:close-event-parser` in cleanup. Closing releases input
opened by the parser, even before the first pull. Repeated closes return
`nil` and caller-supplied streams stay open.

## License

MIT — see [LICENSE](LICENSE).
