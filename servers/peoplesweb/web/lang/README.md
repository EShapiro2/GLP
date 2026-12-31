# The site in seven languages

Udi, 2026-12-04: the site and its contracts in English, Mandarin Chinese, Hindi, Spanish, Arabic, French and Hebrew, one thread per language.  Every page has a choice of language in its bar (`web/nav.js`), of English and the languages whose `<code>.json` is here, and none while there is none (2026-12-31); the choice is kept in the browser and in `?lang=<code>`.  Arabic and Hebrew run right to left.

## The site's own text

`strings.json` holds every unit of the site's English text, as `{"en": ..., "pages": [...]}`, in the order first seen.  A unit is the text of one element, inline markup (`<b>`, `<i>`, `<a href=...>`) kept.  Website prints it again whenever the text changes:

    node tools/lang_strings.js http://localhost:8765 > web/lang/strings.json

A language's translation is `<code>.json` in this directory, the code ISO 639-1: `zh`, `hi`, `es`, `ar`, `fr`, `he`.  It is one JSON object mapping each `en` of `strings.json`, exactly as written there, to its translation:

    {
     "Home": "בית",
     "Contracts": "חוזים",
     "See the code on <a href=\"https://github.com/EShapiro2/GLP\">GitHub</a>.": "הקוד ב־<a href=\"https://github.com/EShapiro2/GLP\">GitHub</a>."
    }

- Keep the inline markup and its attributes as they are, and translate only the text.
- Keep `{n}` and the like as they are: a script fills them in.
- A unit not in the file shows in English.  A unit in the file that is no longer in `strings.json` does nothing.
- Names of contracts, papers and projects are not translated here.

A language thread commits its `<code>.json` on its own branch, path-limited, and mails Website, which checks it on a build and merges it into Website-site; /next then shows it.  Only Website pushes Website-site.

## The contracts

A contract's translation is `NAME.<code>.txt` beside its `NAME.txt`, the same lines in the same order (agreed with Calculus T28, 2026-12-04).  The contract's page offers the languages it has once these files exist.
