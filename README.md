

<!-- README.md is generated from README.qmd. Please edit that file -->

# webrarian <a href="https://coatless-wasm.github.io/webrarian/"><picture><source media="(prefers-color-scheme: dark)" srcset="man/figures/webrarian-logo-dark-animated.svg"><img src="man/figures/logo.svg" align="right" height="139" alt="webrarian website" /></picture></a>

<!-- badges: start -->

[![R-CMD-check](https://github.com/coatless-wasm/webrarian/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/coatless-wasm/webrarian/actions/workflows/R-CMD-check.yaml)
[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
<!-- badges: end -->

<picture><source media="(prefers-color-scheme: dark)" srcset="man/figures/hero-dark.svg"><img class="wr-hero" src="man/figures/hero-light.svg" alt="You write a folder with R files, data and a list of packages. bind() builds it into _site/, one static folder with the page, the workspace, the webR engine, the packages and your files. Readers open it from any static host and get a live R workspace in their browser, with an editor, a console, your files and plots, and nothing to install." width="100%"/></picture>

webrarian turns R scripts, data files and a list of packages into a
static website where R runs in the visitor’s browser through
[webR](https://docs.r-wasm.org/webr/latest/). Nothing runs on a server,
so any static host will do.

Try the [live demo](https://coatless-wasm.github.io/webrarian/demo/).

## Installation

webrarian has been submitted to CRAN and is under review. Once CRAN
accepts it, install it with:

``` r
install.packages("webrarian")
```

Until then, install it from GitHub:

``` r
pak::pak("coatless-wasm/webrarian")
```

`remotes::install_github("coatless-wasm/webrarian")` works too.
webrarian has three requirements:

- R \>= 4.4.
- Docker, only to compile local and GitHub packages. Prebuilt packages
  need none.
- httpuv, to preview a site with `reading_room()`.

## Quick start

``` r
library(webrarian)
catalog("my-site")
acquire_package("dplyr", path = "my-site")
bind("my-site")
reading_room("my-site")
```

Add scripts and data with `acquire_file()`, and publish to GitHub Pages
with `circulate_via_github()`.

Or start from a working example:

``` r
bind(collection_example("data-analysis", dest = "data-analysis-example"))
```

The examples are `"basic"`, `"branded"`, `"data-analysis"`,
`"local-package"` and `"mirror"`. Every function is listed in the
[reference](https://coatless-wasm.github.io/webrarian/reference/).

## Learn more

These articles cover the rest:

- [Getting
  started](https://coatless-wasm.github.io/webrarian/articles/getting-started.html)
- [Choosing
  webrarian](https://coatless-wasm.github.io/webrarian/articles/when-to-use.html)
- [Deployment](https://coatless-wasm.github.io/webrarian/articles/deployment.html)
- [Configuration
  reference](https://coatless-wasm.github.io/webrarian/articles/config-reference.html)

Every site runs exlibris, the browser workspace webrarian includes
prebuilt. For Python,
[pyodidarian](https://coatless-wasm.github.io/pyodidarian/) builds the
same kind of site.

## License

AGPL-3, though the sites and mirrors webrarian generates are yours to
license as you choose (see
[`LICENSE.note`](https://github.com/coatless-wasm/webrarian/blob/main/LICENSE.note)).
Notices for the bundled third-party code are in
[`inst/viewer/THIRD-PARTY.md`](https://github.com/coatless-wasm/webrarian/blob/main/inst/viewer/THIRD-PARTY.md).
