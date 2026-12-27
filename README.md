# template-backend-html

HTML for [template-protocol](https://github.com/egao1980/template-protocol) (milestone T2). Loading the system registers:

| Name | What it is |
|------|-----------|
| `:html-markup` | `markup-emitter`: HTML text, each value escaped for its position through html-protocol (`escape-text` in text, `escape-attribute` in attribute values); a safe value passes through only where `html-protocol:safe-in-context-p` says it is safe (0.5.0) |
| `:xml-markup` | `xml-markup-emitter`: the same for XML (names as given, `<tag/>` for an empty element) |
| `:html-nodes` | `html-node-emitter`: builds an html-protocol `html-document` |
| `:jinja-html` | `jinja-html-syntax`: Jinja that reads its literal text as HTML, so tags become `:element` ops and each `{{ … }}` knows whether it is in text or in an attribute (0.6.0: no file extensions; an environment made by `make-jinja-html-environment` reads `.html` with it) |

```lisp
(asdf:load-system "template-backend-html")

(let ((data (make-hash-table :test 'equal)))
  (setf (gethash "u" data) "<\"&'>")
  (template-protocol:render-template
   (template-protocol:compile-template
    "<a title=\"{{ u }}\">{{ u }}</a>"
    :env (template-backend-html:make-jinja-html-environment))
   data))
;; => "<a title=\"&lt;&quot;&amp;'>\">&lt;\"&amp;'&gt;</a>"
```

`make-jinja-html-environment` is template-backend-jinja's environment (untrusted, Jinja's undefined rules and limits) with syntax `:jinja-html`, emitter `:html-markup` and the filters `safe` and `tojson` (text-only `safe-html`) and `escape` / `e` (0.5.0: `html-protocol:escape-markup`, markupsafe's escape, `safe-markup`). Pass `:emitter :html-nodes` to `compile-template` for a node tree; `html-protocol:serialize` gives the same text as the markup emitter.

**One rule.** An element opened inside a control block (`if`, `for`, a macro, a `set` block) must close inside the same block. Otherwise compiling signals `template-syntax-error` with the line and column of the open tag. Void elements need no end tag and `/>` closes any element; optional end tags (`<li>` without `</li>`) are not inferred. Values are refused inside `<script>`, `<style>` and comments (no JS or CSS escaping), and (0.6.0) in event handler (`on…`), `style` and `srcdoc` attribute values, and right after `<` or `</` (a tag name): put data in a `data-` attribute with `|tojson`. The markup and nodes emitters refuse such attribute values from any front end (`template-render-error`). The URL of a `<meta>` refresh (`content="0;url={{ u }}"`) is checked like `href`.

The markup emitter also takes plain Jinja or Mustache IR: literal text as is, values escaped. The nodes emitter needs structural IR (`template-unsupported-emitter` otherwise, with `use-value`).

**URL attributes (0.2.0).** As in Go html/template, a value that can decide the scheme of a URL attribute (`href`, `src`, `action`, `formaction`, `poster`, `cite`, `xlink:href`, `data-src`, any name with `src` / `uri` / `url`; each URL of `srcset` and `ping`) is checked. Allowed: a relative URL and the schemes the URL policy permits (default `http`, `https`, `mailto`), read as a browser reads them (character references decoded, leading controls and spaces stripped, tab / newline removed, any case). Anything else is written as `#unsafe-url`. The template's own literal URLs are not checked, nor values after literal text that settles the scheme (`/u/{{ id }}`).

- Trusted: an html-protocol `safe-url` value (data, or `{{ u|safe_url }}`). `safe-html` is not trusted here: captures and macro output are `safe-html` too.
- The policy is a policy-protocol policy (action `"url"`, resource the scheme, context `(attribute NAME)` and `(element NAME)`; only `:permit` allows). `(make-url-policy :schemes '("https" "tel"))`; per environment `(make-jinja-html-environment :url-policy p)`, otherwise `*url-policy*` at render time.
- A refused URL signals `unsafe-url` (`signal`, not an error) with a `use-value` restart; `url-decision` returns the policy decision (`policy-proof-text` says why).
- Any front end (0.3.0): the markup and nodes emitters check URL attributes in `emitter-attribute-value` (template-protocol 0.8.0), so Lisp syntax and hand-written IR (`(:attr "href" (:var "u"))`) get the same check as `:jinja-html`. Call `check-url` / `check-url-attribute` on values elsewhere.

```lisp
(template-protocol:render-template
 (template-protocol:compile-template "<a href=\"{{ u }}\">x</a>"
                                     :env (template-backend-html:make-jinja-html-environment))
 (let ((d (make-hash-table :test 'equal))) (setf (gethash "u" d) " JaVaScRiPt:alert(1)") d))
;; => "<a href=\"#unsafe-url\">x</a>"
```

Brief: cl-stack [`docs/capabilities/template.md`](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/template.md), section "template-backend-html (T2)". Tests: `cl-repo test` (the sealed T2 contract, compiled and interpreted).

**safe-html with `+` and `~` (0.3.0).** As Jinja's `Markup`: when one side is `safe-html` the other side is escaped and the result stays safe (0.5.0: `html-protocol:markup-concat`, contexts intersect) (`tp:template-add` / `tp:template-concat` methods, any front end). `safe-html + 1` is an error, as in Jinja. Checked against Jinja 3.1.6 with autoescape (`tests/fixtures/`).

```lisp
(html-protocol:safe-html-string
 (template-protocol:template-add (html-protocol:safe-html "<b>") "<i>"))
;; => "<b>&lt;i&gt;"
```

**i18n (0.4.0).** `make-jinja-html-environment :i18n t` (or `:catalog C`) gives Jinja's `jinja2.ext.i18n` under `:jinja-html`: `{% trans %}`, `_()`, `gettext`, `ngettext`, `pgettext`, `npgettext`. Newstyle under autoescape, as Jinja's `Markup(rv) % variables`: translation text as written, variables escaped, the result `safe-html`. 0.5.0: variables escaped by markupsafe rules (`&#34;` `&#39;`), the result `safe-markup` (as is in an attribute value, as Jinja); a text-only variable gives text-only `safe-html`. 0.7.2: a raw `"` in the translation is written as `&quot;` in an attribute, the rest as is (Jinja writes the `"` and breaks the attribute). Checked against Jinja 3.1.6 with autoescape (`tests/fixtures/jinja-i18n.sexp`, 76 of 76 renders agree).

```lisp
(tp:render-template
 (tp:compile-template "<p>{{ _('Hi <b>%(n)s</b>', n=x) }}</p>"
                      :env (make-jinja-html-environment
                            :catalog (i18n-protocol:make-memory-catalog
                                      :messages '(("Hi <b>%(n)s</b>" "Hallo <b>%(n)s</b>")))))
 (tp:template-dict '("x" "<i>")))
;; => "<p>Hallo <b>&lt;i&gt;</b></p>"
```

**Safe values by context (0.5.0).** On html-protocol 0.6.0. A value is written as is only where `html-protocol:safe-in-context-p` says so: `:text` for text, `:attribute` for attribute values (markup, XML and nodes emitters). `safe-markup` (`|e`, i18n, `+` / `~` of `safe-markup` and strings) is safe in both; `safe-attribute` in attribute values only; `|safe`, `|tojson`, captures, macro output and hand-built `safe-html` in text only, so escaped in an attribute. A user subclass with its own `safe-in-context-p` method is honoured. URL attributes are checked first, as before: only `safe-url` skips the check. Checked against Jinja 3.1.6 (`tests/fixtures/jinja-attr.sexp`, 37 rows, 10 documented divergences).

```lisp
;; "<p title=\"{{ x|e }}\"></p>" with x = "a\"b": as is, as Jinja
;; => "<p title=\"a&#34;b\"></p>"
```

## Changes

### 0.7.2

- i18n under `:jinja-html`: a translation with a raw `"` is escaped once in an attribute (#17). Its variables are escaped already, so only the quotes become `&quot;`; before, the reader saw `&lt;` for a `<`.

### 0.7.1

- URL attributes: a value safe for `:attribute` (`|e`, `safe-markup`, `safe-attribute`) that passes the URL check is written as it is, as Jinja does, not escaped a second time (#14). The check reads the attribute as the browser will (character references decoded), so `&#32;` or `&#59;` in such a value cannot hide a URL of `ping`, `srcset` or a refresh. Other values: escaped, and refused, as before.

### 0.7.0

- template-protocol 0.13.0 (template-protocol#50): the `+` / `~` methods for safe values take the syntax first and leave it unspecialised; `html_concat` passes `current-template-syntax`.
- template-backend-jinja 0.12.0: `:jinja-html` gets Python's operator rules (`{{ true + 1 }}` → `2`, `{{ '%d items' % n }}`).

### 0.6.0

- `<{{ x }}`, `</{{ x }}`: `template-syntax-error` at the `<` (#18).
- Values in `on…`, `style` and `srcdoc` attributes: refused (`:jinja-html` at compile time, the emitters at render time); a `<meta>` refresh URL is checked by the URL policy (#19).
- Jinja filters on safe values (captures, macro output, `|safe`) as on Jinja's `Markup`: `trim`, `upper`, `lower`, `capitalize` keep markup; `replace`, `join`, `indent` escape the other side; `length`, `count`, `first`, `last`, `list`, `reverse` read the string; Python `str()` of a safe value is its string. Checked against Jinja 3.1.6 (`tests/fixtures/jinja-safe-filters.sexp`, 184 of 184 renders agree) (#20).
- No `html` / `htm` file extensions: a plain Jinja environment's `.html` templates stay Jinja (#21).
- template-protocol 0.11.0.

### 0.5.0

- Safe values by context (#13), html-protocol 0.6.0: the emitters decide through `safe-in-context-p`; dynamic attributes keep attribute-safe parts as is (same bytes from the nodes emitter).
- `escape` / `e`: `html-protocol:escape-markup` (`&#34;` / `&#39;` in text output too); a value safe for text unchanged.
- `+` / `~` with safe values: `html-protocol:markup-concat` (markupsafe escaping, contexts intersect).
- i18n under `:jinja-html`: `safe-markup` (as is in attribute values); a raw `"` in the translation or a text-only variable gives text-only `safe-html`.
- `safe`, `tojson`, captures and hand-built `safe-html` stay text-only: escaped in attribute values.

### 0.4.0

- `:i18n` / `:catalog` on `make-jinja-html-environment`: a `jinja-html-syntax` with `:i18n t`; i18n output keeps the newstyle escaping (#11). Needs template-protocol 0.10.0, template-backend-jinja 0.9.0.

### 0.3.0

- URL check moved into the emitters (`emitter-attribute-value` methods on `markup-emitter` and `html-node-emitter`): hand-written IR and other front ends are checked too. The `:jinja-html` lowering no longer writes `html_url` (a value is checked once) (#9).
- `+` and `~` with `safe-html` through `template-add` / `template-concat` (Jinja `Markup`). `:jinja-html` no longer lowers `~` to `html_concat`; the environment's `string` filter keeps `safe-html` (Jinja's `soft_str`) (#4).
- Syntax error and element positions after text Jinja merged across a comment, a raw block or whitespace control are now right (template-backend-jinja `text-segments`) (#2).
- template-protocol 0.8.0, template-backend-jinja 0.7.0.

### 0.2.1

- Character references (literal attribute text, URL scheme reading) decode through html-protocol 0.4.0 `decode-character-references` / `character-reference-at`: the full WHATWG table, attribute-value rules. The private decoders are gone (html-protocol#15).
- A reference that is a WHATWG parse error in literal attribute text (`&bogus;`, `&#0;`, `&amp x`) is a `template-syntax-error`. `&copy;` and the rest of the table now decode.

### 0.2.0

- URL attributes: scheme check through a policy-protocol policy, `safe-url` trust, `unsafe-url` condition (#5). Needs html-protocol 0.3.0.
- Duplicate attributes: the first wins in the markup and nodes emitters (HTML parsers keep the first) (#6).
- `title="{{ m() }}"`: a macro call inside an attribute value is the macro's output, escaped once as attribute text (#3).
- `~` with `safe-html` follows Jinja's `Markup`: the other side is escaped, the result stays `safe-html` (`html-concat`, filter `html_concat`) (#4). `+` with `safe-html` is not handled yet (needs an operator hook in template-protocol).
- template-protocol 0.7.0, template-backend-jinja 0.5.0.

## License

MIT, see [LICENSE](LICENSE).
