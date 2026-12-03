# funtangle

An htmlwidget that untangles R packages. It draws how a package's functions
call one another and shows metadata for each function: documentation,
arguments, lines of code, callers, callees and source. The packages it depends
on appear as grey boxes holding only the functions it actually uses from them.

It works in **Quarto / R Markdown** pages and in **Shiny**, where the search box
covers all of CRAN and loads any package on demand. Inspired by
[foodwebr](https://github.com/lewinfox/foodwebr).

A walkthrough with live demos and a look under the hood is in the vignette:
`vignette("funtangle")`.

## Install

```r
# install.packages("pak")
pak::pak("KrisanatA/funtangle", dependencies = TRUE)  # dependencies = TRUE builds the vignette
```

## Use

```r
library(funtangle)

funtangle("glue")                   # one package
funtangle(c("glue", "foodwebr"))    # several; switch with the search box
funtangle_app("dplyr")              # Shiny app that searches all of CRAN
```

In the widget:

* **Search box** (top left): switch package. In Shiny it searches all of CRAN.
* **Click** a function: highlights what it calls (orange) and what calls it
  (purple), and opens its details in the side panel.
* **Double-click** a function: show only its neighbourhood (two steps either
  way). This is the way to read big packages. Press Esc or the orange chip to
  go back.
* **Find function**: highlight matches; press Enter to jump to one.
* **Zoom** with the buttons in the graph's corner, Ctrl/⌘ + scroll, or a
  pinch; plain scrolling moves the page. Graphs too big to read whole open
  zoomed in on their busiest function; ⤢ fits everything. Pass
  `scroll_zoom = TRUE` to zoom with the plain wheel (as `funtangle_app()` does).
* **Layout**: `auto` uses a layered `dagre` layout up to 250 functions and
  the fast force-directed `fcose` above that.
* **Dependencies** / **Hide unconnected**: toggle the grey dependency boxes
  and functions with no calls.

Node colours: filled blue = exported, white = internal, dashed border =
S3 method, double border = recursive. Box height grows with lines of code.

## How packages are analysed

`funtangle_data()` builds the data and can be used on its own:

```r
d <- funtangle_data("glue")
d
#> <funtangle_data> glue 1.8.1 (installed)
#>   51 functions (16 exported), 546 lines of code, 49 internal calls
#>   uses: crayon (1), DBI (3), knitr (3), rlang (4)
as.data.frame(d)    # one row per function
```

Code is **parsed, never run**. The `source` argument picks where it comes from:

| `source` | Reads | Notes |
|---|---|---|
| `"auto"` | installed copy if there is one, else CRAN | default |
| `"installed"` | the installed namespace | fast; LOC counted from deparsed code |
| `"cran"` | the source tarball from CRAN | no install needed; exact file, line and LOC |
| `"path"` | a local source directory (`path = "."`) | for the package you are writing |

Calls are resolved the way R would resolve them: the package's own functions
first, then `importFrom()`, then `import()` and `Depends` packages, plus every
`pkg::fun`. Calls into base R and the default packages are left out unless
the package declares them or you set `include_base = TRUE`. Functions passed by
name (`lapply(x, helper)`, `do.call("helper", ...)`) count as calls. Formulas,
`quote()` and `x$name` do not.

Known limits: functions created programmatically (R6 methods, function
factories assigned in loops, `setMethod()` bodies) are not picked up. For
`import(pkg)` without `importFrom()`, `pkg` must be installed so its exports
are known.

## Quarto and R Markdown

A static page has no R session behind it, so every package you want to show
is analysed at render time and embedded in the page. The search box switches
between the embedded packages. See
[`inst/examples/quarto-demo.qmd`](inst/examples/quarto-demo.qmd).

````markdown
```{r}
funtangle::funtangle(c("glue", "foodwebr"), height = "650px")
```
````

## Shiny

```r
library(shiny)
library(funtangle)

ui <- fluidPage(funtangleOutput("web", height = "720px"))

server <- function(input, output, session) {
  output$web <- renderFuntangle(funtangle("glue", choices = cran_packages()))
  funtangle_observe("web")   # analyse packages picked in the search box
}

shinyApp(ui, server)
```

The widget reports back through these inputs:

* `input$web_package`: the package shown
* `input$web_function`: the function last clicked (`list(package, name, external)`)
* `input$web_request`: a package the user picked that is not loaded yet
  (handled for you by `funtangle_observe()`)

To push a package yourself, use `funtangle_update(funtangle_proxy("web"), "dplyr")`.
A full example is in [`inst/examples/shiny-app.R`](inst/examples/shiny-app.R).

## Options

* `options(funtangle.repos = "https://…")`: repository to search and download from
* `options(funtangle.cache_dir = "…")`: where CRAN sources are unpacked
  (default: a temporary directory)

## Bundled JavaScript

[Cytoscape.js](https://js.cytoscape.org) 3.35.0,
[cytoscape-dagre](https://github.com/cytoscape/cytoscape.js-dagre) 4.1.0 and
[cytoscape-fcose](https://github.com/iVis-at-Bilkent/cytoscape.js-fcose) 2.2.0
(with layout-base and cose-base), all MIT licensed. Their licence files are
in `inst/htmlwidgets/lib/`.
