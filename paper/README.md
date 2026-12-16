# JOSS submission

Manuscript for the [Journal of Open Source Software](https://joss.theoj.org)
describing writR.

| File | Role |
|---|---|
| `paper.qmd` | Source of the manuscript (edit this one) |
| `paper.bib` | References |
| `paper.md` | Rendered from `paper.qmd`; JOSS builds the article from it, so commit it |
| `figures/` | Figures used in the paper |
| `_quarto.yml`, `joss-front-matter.ts` | Quarto settings; the script copies the YAML header of `paper.qmd` to `paper.md` unchanged, as JOSS needs it |

## Render

From the root of the repository, with [Quarto](https://quarto.org) 1.4 or later:

```bash
quarto render paper
```

This writes `paper.md` and a local preview, `paper-preview.pdf` (not
committed). The PDF in the JOSS layout is built on GitHub by the
[Draft PDF workflow](../.github/workflows/draft-pdf.yaml) on every push that
changes `paper/`; download it from the workflow run (artifact `paper`). The
workflow fails if the committed `paper.md` is older than `paper.qmd`.

## Before submitting

- [ ] Check the research impact statement, the AI usage disclosure and
      the acknowledgements.
- [ ] Check the affiliation (and add its ROR identifier if wanted).
- [ ] Check every reference in `paper.bib` against its DOI.
- [ ] Keep the paper between 750 and 1750 words.
- [ ] Make a release of the package and archive it (Zenodo), as JOSS asks
      for an archive DOI once the review is accepted.
- [ ] Submit at <https://joss.theoj.org/papers/new> with the repository URL.
