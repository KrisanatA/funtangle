# funtangle

An htmlwidget that untangles R packages. It draws how a package's functions
call one another, including S3/S4 dispatch and R6 methods, and shows metadata
for each function: documentation, signature, callers, callees, source, lines of
code, cyclomatic complexity, fan-in/fan-out, whether anything reaches it, and
whether the tests use it. The packages it depends on appear as grey boxes
holding only the functions it actually uses from them.

It reads packages from CRAN (including archived versions), GitHub,
Bioconductor, r-universe, a local folder or your library. It works in
**Quarto / R Markdown** pages and in **Shiny**, where the search box covers all
of CRAN and loads any package on demand. Inspired by
[foodwebr](https://github.com/lewinfox/foodwebr).

![funtangle showing its example package: exported functions in blue,
internal ones in white, dotted teal arrows from S3 and S4 generics to their
methods, R6 methods named Class$method, dependency functions in grey boxes,
and a details panel with package statistics](man/figures/shapes-type.png)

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
funtangle("r-lib/cli")              # from GitHub
funtangle("glue@1.6.0")             # an archived CRAN release
funtangle_app("dplyr")              # Shiny app that searches all of CRAN

# the bundled example package, opened on one function
funtangle(funtangle_data("shapes", path = funtangle_example()), focus = "area")
```

In the widget:

* **Search box** (top left): switch package. In Shiny it searches all of CRAN
  and also takes specs such as `r-lib/cli`, `glue@1.6.0` or `bioc::Biobase`.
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
* **Colour**: colour functions by type (default), cyclomatic complexity,
  tests, unused, or coverage (when you pass covr results). The legend under
  the graph explains the colours.
* **Dependencies** / **Hide unconnected**: toggle the grey dependency boxes
  and functions with no calls.

Node styles: filled blue = exported, white = internal, thick border = generic,
dashed border = method, cut corners = S4, barrel = R6 method, double border =
recursive, dotted teal arrow = dispatch from a generic to a method. Box height
grows with lines of code.

## Try it on the example package

funtangle ships the source of *shapes*, a small package with one of
everything it looks for: S3 generics and methods, an S4 class, two R6
classes (one inheriting from the other), function factories, a complex
function, dead code and tests. It also ships the coverage covr measured for
those tests, so you can see every view without running anything:

```r
shapes <- funtangle_data("shapes",
  path = funtangle_example(),
  coverage = funtangle_example("coverage")
)
shapes
#> <funtangle_data> shapes 0.1.0 (local source)
#>   35 functions (18 exported), 102 lines of code, 22 internal calls
#>   2 S3 generics, 7 S3 methods, 1 S4 generic, 3 S4 methods, 7 R6 methods
#>   2 unused, 15 of 35 tested, 33.9% line coverage, mean complexity 1.3
#>   uses: methods (1), stats (1), tools (1)

df <- as.data.frame(shapes)
df[df$name %in% c("Canvas$add", "GridCanvas$add", "area", "area.default",
                  "classify", "area_from_radius", "double_size"),
   c("name", "kind", "complexity", "fan_in", "unused", "tested", "coverage")]
#>              name       kind complexity fan_in unused   tested coverage
#>        Canvas$add  r6_method          1      1  FALSE indirect      100
#>    GridCanvas$add  r6_method          1      0  FALSE     none        0
#>              area s3_generic          1      4  FALSE   direct      100
#>      area.default  s3_method          1      1  FALSE indirect        0
#>          classify   function          9      1  FALSE     none        0
#>  area_from_radius   function          1      1   TRUE     none        0
#>       double_size   function          1      0  FALSE     none       NA

funtangle(shapes, colour_by = "coverage")
```

![The same graph coloured by test coverage: functions the tests ran in
green, functions they never ran in red, and grey where covr has no
data](man/figures/shapes-coverage.png)

What this shows:

* `area()` has a fan-in of 4, and its methods aren't orphans: the dotted
  arrows link them to the generic.
* `GridCanvas$add` is a different function from `Canvas$add`, though covr
  calls both `add`. It calls `Canvas$add` through `super$add()`.
* `area.default` is *tested indirectly*, because the tests call `area()`, but
  its coverage is 0%: no test ever gets there. Reading the tests tells you
  what *could* run; coverage tells you what did.
* `classify()` is the most complex function, and nothing tests it.
* `area_from_radius()` is dead code.
* `double_size()` is made by a factory (`scaler(2)`), so it has no lines of
  its own for covr to measure.

## How packages are analysed

`funtangle_data()` builds the data and can be used on its own:

```r
d <- funtangle_data("glue")
d
#> <funtangle_data> glue 1.8.1 (installed)
#>   51 functions (16 exported), 546 lines of code, 49 internal calls
#>   1 S3 generic, 16 S3 methods
#>   mean complexity 2.6
#>   uses: crayon (1), DBI (3), knitr (3), rlang (4)
as.data.frame(d)    # one row per function: kind, loc, complexity, fan_in, fan_out, unused, tested, ...
```

Code is **parsed, never run**. `package` takes a name or a pak-style spec:

| `package` | Reads |
|---|---|
| `"glue"` | the installed copy, else CRAN |
| `"glue@1.6.0"`, `"cran::glue@1.6.0"` | that CRAN version (archived ones too) |
| `"bioc::Biobase"` | Bioconductor (`bioc_repos()`) |
| `"universe::r-lib/cli"` | an r-universe |
| `"r-lib/cli"`, `"github::owner/repo/subdir@ref"` | GitHub |

`source = "path", path = "."` reads a local source directory. Installed copies
give lines of code from deparsed code and no file/line numbers;
`prefer_source = TRUE` analyses the source of the same version instead (from
CRAN, Bioconductor, r-universe or the GitHub commit it was installed from).

What is found: top-level functions (including chains and `assign()`),
functions made by factories (`add2 <- make_adder(2)`, `Vectorize()`,
`purrr::partial()`, ...), S4 generics and methods (`generic,Class`) and R6
methods (`Class$method`, with `self$`, `private$`, `super$` and `Class$new()`
resolved).

Calls are resolved the way R would resolve them: the package's own functions
first, then `importFrom()`, then `import()` and `Depends` packages, plus every
`pkg::fun`. An `import()`ed package that isn't installed has its NAMESPACE
fetched from CRAN (`fetch_deps = FALSE` turns this off). Calls into base R and
the default packages are left out unless the package declares them or you set
`include_base = TRUE`. Functions passed by name (`lapply(x, helper)`,
`do.call("helper", ...)`) count as calls. Formulas, `quote()` and `x$name` do
not, and nor do names shadowed by an argument or by a local function assigned
earlier in the body.

Generics are linked to their methods (S3 through `UseMethod()`, the NAMESPACE
and `s3_register()`; S4 through `setGeneric()`/`setMethod()`), so methods no
longer look uncalled.

Measures: cyclomatic complexity, fan-in and fan-out, **unused** (not reachable
from exports, hooks, registered methods or top-level code), and **tested**
(the tests in `tests/` or `inst/tinytest/` refer to the function, directly or
through calls; read statically). For line coverage, run covr and pass it in:
`funtangle_data("mypkg", path = ".", coverage = covr::package_coverage("."))`.

Known limits: functions made in loops or with run-time names, reference
classes, calls through strings built at run time or through stored R6 objects
(`obj$add()`) are not seen. See the vignette for details.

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
* `input$web_request`: a package (or spec) the user picked that is not loaded yet
  (handled for you by `funtangle_observe()`)

To push a package yourself, use `funtangle_update(funtangle_proxy("web"), "dplyr")`.
A full example is in [`inst/examples/shiny-app.R`](inst/examples/shiny-app.R).

## Options

* `funtangle.repos`: CRAN-like repository to search and download from
* `funtangle.bioc_repos`: Bioconductor repository (default: current release)
* `funtangle.cache_dir`: where downloaded sources are unpacked (default: a
  temporary directory)
* `funtangle.prefer_source`, `funtangle.fetch_deps`: defaults for those
  arguments

## Bundled JavaScript

[Cytoscape.js](https://js.cytoscape.org) 3.35.0,
[cytoscape-dagre](https://github.com/cytoscape/cytoscape.js-dagre) 4.1.0 and
[cytoscape-fcose](https://github.com/iVis-at-Bilkent/cytoscape.js-fcose) 2.2.0
(with layout-base and cose-base), all MIT licensed. Their licence files are
in `inst/htmlwidgets/lib/`.
