# Generator of jinja-attr.sexp: Jinja 3.1.6 with autoescape, jinja2.ext.i18n
# (newstyle gettext over the catalog of gen-jinja-i18n.py), safe values as
# markupsafe.Markup. Run from the repo root:
#   uv run --with jinja2==3.1.6 python -I tests/fixtures/gen-jinja-attr.py > tests/fixtures/jinja-attr.sexp
# Attribute positions and quotes (template-backend-html 0.5.0, #13; brief:
# template.md "Safe values by context (0.5.0)").
# Each row: (TEMPLATE EXPECTED), EXPECTED a string or :error (Jinja raises).
# A row where :jinja-html diverges on purpose is
#   (TEMPLATE OURS :diverges REASON :jinja JINJA)
# OURS is what the test expects, JINJA what Jinja writes.
# Data: m and h are both Markup('<em>x</em>') here. The Lisp test passes m as
# html-protocol safe-markup (escaped text: text and attribute) and h as a
# hand-built safe-html (text only), so rows with h in an attribute diverge.
import jinja2
from markupsafe import Markup

CATALOG = {
    "Hello": "Hallo",
    "Hi <b>%(n)s</b>": "Hallo <b>%(n)s</b> & Co",
    "A & B": "A & B",
    "%(num)d <i>apple</i>": ("%(num)d <i>Apfel</i>", "%(num)d <i>Äpfel</i>"),
    ("menu", "Open & close"): "Öffnen & schließen",
    "Say %(w)s": 'Sag "%(w)s"',
}


class Translations:
    def gettext(self, s):
        return CATALOG.get(s, s)

    def ngettext(self, s, p, n):
        t = CATALOG.get(s)
        if isinstance(t, tuple):
            return t[0] if n == 1 else t[1]
        return s if n == 1 else p

    def pgettext(self, c, s):
        return CATALOG.get((c, s), s)

    def npgettext(self, c, s, p, n):
        return s if n == 1 else p


DATA = {
    "m": Markup("<em>x</em>"),
    "h": Markup("<em>x</em>"),
    "x": "a\"b'<&",
    "q": '"',
    "d": {"a": "<"},
    "n": 2,
}

CASES = [
    # safe values written as is in attributes (escape, Markup data, operators)
    '<p title="{{ m }}">{{ m }}</p>',
    '<p title="{{ x|e }}">{{ x|e }}</p>',
    '<p title="{{ x|escape }}"></p>',
    '<p title="{{ x|e|e }}"></p>',
    '<p title="&amp; {{ x|e }} b"></p>',
    '<p title="[{{ m }}|{{ x|e }}]"></p>',
    '<p title="{{ m ~ q }}"></p>',
    '<p title="{{ q ~ m }}"></p>',
    '<p title="{{ m + q }}"></p>',
    '<p title="{{ q + m }}"></p>',
    '<p title="{{ m ~ n }}"></p>',
    '<p title="{{ x|e ~ x }}"></p>',
    '<p title="{{ x + x|e }}"></p>',
    '<p title="{{ m ~ x|e ~ q }}"></p>',
    # i18n results: variables escaped by markupsafe, written as is
    "<p title=\"{{ _('Hi <b>%(n)s</b>', n=x) }}\"></p>",
    "<p title=\"{{ _('Hello') ~ q }}\"></p>",
    "<p title=\"{{ gettext('Not in the catalog %(v)s', v=q) }}\"></p>",
    "<p title=\"{{ ngettext('%(num)d <i>apple</i>', '%(num)d <i>apples</i>', n) }}\"></p>",
    "<p title=\"{{ ngettext('one %(w)s', 'many %(w)s', n, w=x) }}\"></p>",
    "<p title=\"{{ pgettext('menu', 'Open & close') }}\"></p>",
    "<p title=\"{{ npgettext('menu', 'one %(w)s', 'many %(w)s', n, w=q) }}\"></p>",
    "<p title=\"{{ _('Hi <b>%(n)s</b>', n=m) }}\"></p>",
    # text position: quotes escaped as markupsafe does
    "<p>{{ x|e }}|{{ h ~ q }}|{{ q + h }}</p>",
    "<p>{{ _('Hi %(n)s', n=x) }}</p>",
    "<p>{% trans v=x %}Hi <b>{{ v }}</b>{% endtrans %}</p>",
    "<p>{% trans count=n, v=q %}{{ count }} {{ v }}{% pluralize %}{{ count }} {{ v }}s{% endtrans %}</p>",
    "<p>{{ _('Say %(w)s', w=x) }}</p>",
    # intentional divergences (text-only values stay escaped in attributes)
    '<p title="{{ h }}"></p>',
    '<p title="{{ h ~ q }}"></p>',
    '<p title="{{ x|safe }}"></p>',
    '<p title="{{ x|safe|e }}"></p>',
    '<p data-x="{{ d|tojson }}"></p>',
    '{% set c %}<b>{{ x }}</b>{% endset %}<p title="{{ c }}"></p>',
    '{% macro mm(v) %}<i>{{ v }}</i>{% endmacro %}<p title="{{ mm(x) }}"></p>',
    "<p title=\"{{ _('Say %(w)s', w=x) }}\"></p>",
    "<p title=\"{{ _('Hi <b>%(n)s</b>', n=h) }}\"></p>",
    '<p title="{{ q }}|{{ x }}"></p>',
]

# Rows where :jinja-html writes something else on purpose: (ours, reason).
DIVERGENCES = {
    '<p title="{{ h }}"></p>': (
        '<p title="&lt;em>x&lt;/em>"></p>',
        "hand-built safe-html is text-only: escaped in an attribute",
    ),
    '<p title="{{ h ~ q }}"></p>': (
        '<p title="&lt;em>x&lt;/em>&amp;#34;"></p>',
        "markup-concat with a text-only part is text-only: escaped in an attribute",
    ),
    '<p title="{{ x|safe }}"></p>': (
        "<p title=\"a&quot;b'&lt;&amp;\"></p>",
        "|safe is text-only: escaped in an attribute (Jinja breaks the attribute)",
    ),
    '<p title="{{ x|safe|e }}"></p>': (
        "<p title=\"a&quot;b'&lt;&amp;\"></p>",
        "escape of a text-only value returns it unchanged: still text-only",
    ),
    '<p data-x="{{ d|tojson }}"></p>': (
        '<p data-x="{&quot;a&quot;: &quot;\\u003c&quot;}"></p>',
        "|tojson is text-only (raw double quotes): escaped in an attribute",
    ),
    '{% set c %}<b>{{ x }}</b>{% endset %}<p title="{{ c }}"></p>': (
        "<p title=\"&lt;b>a&quot;b'&amp;lt;&amp;amp;&lt;/b>\"></p>",
        "captures are text-only: escaped in an attribute",
    ),
    '{% macro mm(v) %}<i>{{ v }}</i>{% endmacro %}<p title="{{ mm(x) }}"></p>': (
        "<p title=\"&lt;i>a&quot;b'&amp;lt;&amp;amp;&lt;/i>\"></p>",
        "macro output is a capture, text-only: escaped in an attribute",
    ),
    "<p title=\"{{ _('Say %(w)s', w=x) }}\"></p>": (
        '<p title="Sag &quot;a&amp;#34;b&amp;#39;&amp;lt;&amp;amp;&quot;"></p>',
        "a translation with a raw double quote is text-only: escaped in an attribute (Jinja breaks the attribute)",
    ),
    "<p title=\"{{ _('Hi <b>%(n)s</b>', n=h) }}\"></p>": (
        '<p title="Hallo &lt;b>&lt;em>x&lt;/em>&lt;/b> &amp; Co"></p>',
        "a text-only variable makes the i18n result text-only: escaped in an attribute",
    ),
    '<p title="{{ q }}|{{ x }}"></p>': (
        "<p title=\"&quot;|a&quot;b'&lt;&amp;\"></p>",
        "plain strings: html-protocol escape-attribute (decodes to the same value as markupsafe's)",
    ),
}

env = jinja2.Environment(extensions=["jinja2.ext.i18n"], autoescape=True)
env.install_gettext_translations(Translations(), newstyle=True)


def lisp_string(s):
    return '"' + s.replace("\\", "\\\\").replace('"', '\\"') + '"'


rows = []
for source in CASES:
    try:
        jinja = lisp_string(env.from_string(source).render(**DATA))
    except Exception:
        jinja = ":error"
    if source in DIVERGENCES:
        ours, reason = DIVERGENCES[source]
        assert lisp_string(ours) != jinja, source
        rows.append(f"({lisp_string(source)}\n {lisp_string(ours)}\n :diverges {lisp_string(reason)}\n :jinja {jinja})")
    else:
        rows.append(f"({lisp_string(source)}\n {jinja})")
assert set(DIVERGENCES) <= set(CASES)
print(";;; Generated by gen-jinja-attr.py from Jinja %s; do not edit." % jinja2.__version__)
print("(" + "\n ".join(rows) + ")")
