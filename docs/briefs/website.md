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
- **Research:** the working paper (maintained by the author outside this
  repository), the formalization and benchmark results.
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

## CI/CD

- On every pull request:
  - generate the reference;
  - build the site;
  - check links;
  - fail if a construct in the interface has no reference page.
- On every release tag, build the site from that tag and deploy it to GitHub
  Pages with `actions/deploy-pages`.
- **Versions:** each release keeps its reference under `/v/VERSION/`, with
  `/latest/` pointing at the newest. Deferred: hosting the versioned docs on
  [Read the Docs](https://docs.readthedocs.io/en/stable/intro/astro.html),
  which builds each tag and serves a version switcher. Evaluate it when the
  second release with a reference ships.

## Done

- `site/` builds in CI and deploys on a tag.
- The reference is generated for every construct the interface declares.
- No generated page is committed.
- The author's handwritten pages are live.
