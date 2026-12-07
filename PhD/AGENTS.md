# Project notes

## Bibliography (references.bib)

The thesis uses Quarto's `typst` format, which parses `references.bib` with Typst's
BibTeX reader rather than Pandoc. Two things break it:

- Bare `$` characters in field values (e.g. `US$55 Billion`) cause a misleading
  "failed to parse BibLaTeX (unexpected end of file)" error. Escape them as `\$`.
- Duplicate entry keys cause "failed to parse BibLaTeX (duplicate key ...)".

`PhD/references.bib` is copied from `../references.bib` (a Zotero export), so every
re-export reintroduces both problems. After copying, check with
`grep -n '[^\\]\$' references.bib` and look for repeated `@type{key,` lines before
rendering. Fix the parent file too, otherwise the next copy undoes the fix.
