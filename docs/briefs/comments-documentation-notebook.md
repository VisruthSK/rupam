# Comments, API documentation and notebook narrative

**Status:** Proposed design

## Purpose

Keep scientific explanation and executable analysis in the same ordinary `.rp` file. The notebook remains a frontend to Rupam, not a separate document format. Introduce checked API documentation independently of notebook support, so the REPL, language server, generated reference and agent interface can share it.

## Syntax

| Form | Purpose |
|---|---|
| `#` | Ordinary line comment |
| `#= ... =#` | Ordinary block comment |
| `#doc ... doc#` | Structured API documentation |
| `#md ... md#` | Scientific narrative |

```rupam
# Convert measurements before aggregation.

#=
Historical measurements are recorded in kilograms.
The current input records grams.
=#

#doc
Convert grams to kilograms.

@param x Measurement in grams.
@returns Measurement in kilograms.

@example
kg(1000.0)
doc#
kg(x) := x / 1000.0

#md
# Penguin morphology

Compare body mass across species after excluding
missing measurements.
md#
```

The named delimiters are short and paired. Long prose requires no per-line prefixes. Ordinary block comments may nest. Recognize `#doc` and `#md` only as standalone opening lines, and their matching terminators only as standalone closing lines, allowing surrounding whitespace. Treat their bodies as raw text without Rupam interpolation. A proposed escape for a literal closing delimiter on its own line is a leading backslash; remove that escape when extracting the body. Report unterminated blocks at their opening spans. The formatter preserves prose, indentation, equations and fenced examples.

## Checked API documentation

A `#doc` block attaches to the immediately following declaration. Its first paragraph is the summary. Structured fields carry Markdown content, except fields containing executable examples or declaration references, which have defined grammars.

````rupam
#doc
Median absolute deviation, scaled for consistency with
standard deviation under normality.

@param x Observations whose dispersion is measured.
@returns A robust estimate of dispersion.

@details
The estimator is

$$
\operatorname{MAD}(x) = 1.4826\operatorname{median}
\left(|x_i-\operatorname{median}(x)|\right).
$$

See [@rousseeuw1993] for alternative robust scale estimators.

@example
```rupam
mad([1.0, 2.0, 3.0, 4.0, 100.0])
```

@seealso median, sd
doc#
mad(x) := 1.4826 * median(abs(x - median(x)))
````

The function definition is drawn from the existing standard library; the documentation syntax is proposed.

| Field | Rule |
|---|---|
| Summary | Required first paragraph |
| `@param name` | Exactly once per public function parameter |
| `@returns` | Required for public functions |
| `@field name` | Each public record field, where applicable |
| `@constructor name` | Each public variant constructor, where applicable |
| `@details`, `@note` | Optional explanation and qualifications |
| `@example` | Repeatable; required for published standard-library functions |
| `@seealso` | Checked declaration references |
| `@references` | Optional additional references |
| `@deprecated` | Explanation when a declaration is deprecated |

Recognize tags at the beginning of a line outside fenced code blocks. Permit descriptions on the same line or subsequent lines. Reject unknown tags, duplicate singleton fields, duplicate parameter entries, unknown names and missing required entries in strict documentation checking. Use declaration-specific schemas: a constant or type does not require a return description.

Generate signatures, parameter types, result types, contextual requirements, shape constraints and other available semantic facts from the compiler. Authors describe scientific meaning, assumptions, interpretation and references. Do not require them to restate inferred types or policies. Documentation checking does not prove the scientific claims in prose.

Check examples in isolated contexts. Execute designated doctests in the test suite, with explicit expected results where supplied; do not execute examples when opening help or rendering documentation. Keep documentation diagnostics separate from computational diagnostics. Incomplete documentation should not block exploratory work, but strict package publication and release-reference generation should reject it.

## Shared scientific Markdown

Both `#doc` prose and `#md` narrative support CommonMark with tables, strikethrough, task lists and footnotes; fenced code; links and project-relative images; inline `$...$` and display `$$...$$` mathematics; and Pandoc-style citations such as `[@rousseeuw1993]`.

Use BibTeX or CSL JSON bibliographies, configured in `rupam.toml`, with CSL citation formatting. Resolve references locally and diagnose missing citation keys. Use checked declaration links in API documentation. Specify the exact supported Markdown extensions and citation grammar rather than promising full Pandoc compatibility.

Cmarkit is a candidate OCaml Markdown parser; KaTeX is a candidate browser math renderer. Select a lightweight CSL-compatible citation implementation after checking portability and dependency cost. KaTeX supports mathematical LaTeX notation, not arbitrary TeX documents. Bundle frontend assets, CSS and fonts locally; no CDN, TeX installation, Node installation or Pandoc runtime should be required for notebook use. Sanitize rendered HTML and restrict local asset access to authorized project paths. Rendering failures must not invalidate an analysis.

## Notebook specification amendment

Replace the existing requirement that presentation annotations live apart from `.rp` source with the following:

> The notebook opens and saves ordinary `.rp` programs. Code cells contain ordered top-level Rupam items. Narrative cells are views of `#md ... md#` blocks in the same source file, rendered in source order. Editing narrative updates the underlying source. API documentation remains attached to its declaration and is available through inspection and help. Ordinary comments remain source comments.
>
> Store cell identities, layout, collapsed outputs, panel dimensions and other presentation state separately from executable source. Preserve unsaved drafts separately. Scientific explanations, assumptions and interpretations belong in source, not notebook metadata. An ordinary `.rp` file can be opened without conversion, cell markers or notebook-specific executable constructs.
>
> Narrative and documentation blocks have no computational effects or dependency edges. A prose-only edit does not reexecute analytical items or invalidate their values or evidence. Update source spans and documentation diagnostics as necessary. Preserve the session's existing revision, cancellation, stale-output, atomic-publication and explicit-effect rules. Reopening must not replay effects.

For example:

```rupam
#md
# Penguin morphology

Compare standardized body mass within species.

$$
z_i = \frac{x_i-\bar{x}}{s}
$$
md#

penguins := read_csv(p"penguins.csv")

penguins |> mutate(
    z := standardize(body_mass_g),
    by = species,
    missing = skip
)
```

The notebook displays the heading, prose and equation followed by the code and its result. The same file remains suitable for the REPL, ordinary editors and native compilation. Quarto export converts narrative blocks to Markdown and executable items to code cells, preserving citations and mathematics. API documentation should not become notebook narrative by default.

## Implementation and acceptance

Introduce the lexer, formatter and shared documentation model alongside the alpha.4 declarative language interface. The 0.2.0 notebook consumes that model rather than implementing its own documentation system. Package publication checks can build on it when modules and packages arrive.

- Test all four comment forms, nesting of ordinary block comments, literal terminators, CRLF, Unicode, malformed blocks and formatter round trips.
- Check documentation attachment, parameter coverage, declaration links, citation resolution and isolated examples.
- Verify that adding or editing valid comments preserves computational Core, generated executable behavior and analytical dependencies (source maps may change).
- Open an ordinary program without notebook metadata; edit narrative, save, reopen and compile it without conversion or loss of prose.
- Verify that prose-only edits do not rerun pure computations or replay effects.
- Test offline Markdown, mathematics and citations on native Windows, macOS and Linux builds; verify safe rendering and bounded asset access.
- Verify Quarto export preserves narrative order, equations and bibliography references.

## Scope and open decisions

This is a proposal, not a description of implemented syntax. The exact citation library, declaration-link syntax, doctest expected-output convention and package-level documentation attachment remain to be selected. The standalone delimiter escape and documentation validation rules above are proposed defaults. No repository files have been modified and no lexer or rendering implementation has been tested.

Existing specifications: [Notebook](https://github.com/VisruthSK/rupam/blob/main/docs/spec/notebook.md), [Types](https://github.com/VisruthSK/rupam/blob/main/docs/spec/types.md), [Roadmap](https://github.com/VisruthSK/rupam/blob/main/docs/roadmap.md).
