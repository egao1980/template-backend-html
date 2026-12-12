# template-backend-html

HTML for [template-protocol](https://github.com/egao1980/template-protocol) (milestone T2). Loading the system registers:

| Name | What it is |
|------|-----------|
| `:html-markup` | `markup-emitter`: HTML text, each value escaped for its position through html-protocol (`escape-text` in text, `escape-attribute` in attribute values); `safe-html` values pass through |
| `:xml-markup` | `xml-markup-emitter`: the same for XML (names as given, `<tag/>` for an empty element) |
| `:html-nodes` | `html-node-emitter`: builds an html-protocol `html-document` |
| `:jinja-html` | `jinja-html-syntax`: Jinja that reads its literal text as HTML, so tags become `:element` ops and each `{{ … }}` knows whether it is in text or in an attribute (file extensions `html`, `htm`) |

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

`make-jinja-html-environment` is template-backend-jinja's environment (untrusted, Jinja's undefined rules and limits) with syntax `:jinja-html`, emitter `:html-markup` and the filters `safe`, `escape` / `e` and `tojson` returning `safe-html`. Pass `:emitter :html-nodes` to `compile-template` for a node tree; `html-protocol:serialize` gives the same text as the markup emitter.

**One rule.** An element opened inside a control block (`if`, `for`, a macro, a `set` block) must close inside the same block. Otherwise compiling signals `template-syntax-error` with the line and column of the open tag. Void elements need no end tag and `/>` closes any element; optional end tags (`<li>` without `</li>`) are not inferred. Values are refused inside `<script>`, `<style>` and comments (no JS or CSS escaping): put data in a `data-` attribute with `|tojson`.

The markup emitter also takes plain Jinja or Mustache IR: literal text as is, values escaped. The nodes emitter needs structural IR (`template-unsupported-emitter` otherwise, with `use-value`).

Brief: cl-stack [`docs/capabilities/template.md`](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/template.md), section "template-backend-html (T2)". Tests: `cl-repo test` (the sealed T2 contract, compiled and interpreted).

## License

MIT, see [LICENSE](LICENSE).
