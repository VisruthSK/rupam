# The website

**Status:** Not started; part of `0.0.0-alpha.4`, after the language interface
([brief](language-interface.md)).

## Objective

A researcher understands Rupam and can try it within minutes. The language
reference is generated from the language interface, so it cannot drift from
the checker. Every other word on the site is handwritten by the author: an
agent builds the machinery and never writes or edits prose for the site.

## Structure

- **Try Rupam:** a browser playground with preloaded datasets. It needs the
  browser compiler (alpha.5); until then, link to installation.
- **Learn:** a short, example-driven introduction.
- **Language reference:** generated (see below).
- **Design:** motivation and semantic decisions.
- **Research:** the [working paper](https://www.visruth.com/drafts/Rupam.pdf),
  the formalization and benchmark results.
- **Integrations:** R, Polars, data-dict, Positron and Quarto, as each lands.

The landing page leads with an interesting analytical problem, not compiler
internals. A three-minute demonstration shows:
1. extracting a grouped function;
2. resolving an analytical diagnostic;
3. working with an agent;
4. exporting idiomatic R.

## Build

- **[Astro](https://astro.build/)** for presentation, in `site/`, with pages in
  Markdown or MDX that the author writes.
- **The reference generator** is an OCaml executable in `dev/`, which links the
  compiler library. It reads the language interface and writes Markdown pages
  into `site/src/content/reference/`, one per construct: syntax, typing rule,
  requirements, examples from its conformance cases, and diagnostics. The
  generated pages are build outputs and are never edited by hand.
- **Agents:** an agent may build and maintain the Astro components, the
  generator and the pipeline. Only the author writes the site's prose. Add
  that rule to `AGENTS.md`.

## CI/CD and versions

Every release builds and archives its own complete, self-contained static
website. Old versions are never rebuilt; their built artefacts are kept, so
historical documentation survives later changes to Astro, its dependencies
and the site's design.

```
/                         latest stable release
/dev/                     development version, from main
/versions/0.0.0-alpha.4/  one directory per release, never touched again
/versions/0.1.0/
```

- Each version directory holds its own documentation and generated reference,
  syntax highlighting and diagnostics, examples with their generated R and
  Python, search index, JavaScript and CSS. From alpha.5 it also holds the
  matching browser compiler and playground as a client-side bundle.
- On every pull request: generate the reference, build the site, check links,
  and fail if a construct in the interface has no reference page.
- On `main`: build and deploy `/dev/`.
- On a release tag: build the site from that tag, archive the built output as
  a release asset, deploy it to `/versions/VERSION/`, point `/` at it when it
  is the newest stable release, and add it to a central `versions.json`
  manifest. Existing version directories are never modified.
- A version selector on every page reads `versions.json`; search is per
  version, from that version's own index.
- Deploy with `actions/deploy-pages` (or a host that keeps prior uploads),
  assembling the published tree from the archived release assets plus the new
  build, so no old version is ever rebuilt. [Read the Docs](https://docs.readthedocs.io/en/stable/intro/astro.html)
  remains a deferred alternative.

## Done

- `site/` builds in CI, `/dev/` deploys from `main`, and a tag deploys a
  permanent, self-contained `/versions/VERSION/` listed in `versions.json`.
- The reference is generated for every construct the interface declares.
- No generated page is committed.
- The author's handwritten pages are live.
