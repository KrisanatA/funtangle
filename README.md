# funtangle

An htmlwidget that untangles R packages. It draws how a package's functions
call one another, including S3/S4 dispatch and R6 methods, and shows metadata
for each function: documentation, signature, callers, callees, source, lines of
code, cyclomatic complexity, fan-in/fan-out, whether anything reaches it, and
whether the tests use it. The packages it depends on appear as grey boxes
holding only the functions it actually uses from them.

The analysis is a tidy network: `funtangle_graph()` returns a
[tidygraph](https://tidygraph.data-imaginist.com) `tbl_graph` with one node
per function (its metadata as columns) and one edge per call (weighted by the
number of call sites), and `funtangle_files()` collapses it to the R scripts
the functions live in, with the calls between files as edges.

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
funtangle(funtangle_graph("shapes", path = funtangle_example()), focus = "area")

# the same package, file by file
funtangle(funtangle_graph("shapes", path = funtangle_example()), view = "files")
```

In the widget:

* **Search box** (top left): switch package. In Shiny it searches all of CRAN
  and also takes specs such as `r-lib/cli`, `glue@1.6.0` or `bioc::Biobase`.
* **Click** a function: highlights what it calls (orange) and what calls it
  (purple), and opens its details in the side panel.
* **Big packages open as a map**: one box per source file (or per cluster
  of functions that call one another, for installed packages), with the
  calls between two boxes merged into one arrow. **Double-click a box** to
  open it into its functions. Helpers called from everywhere ("hubs", with
  an amber glow) and dependency boxes draw their arrows only for the
  selected function, so they don't tie everything together.
* **Double-click** a function: show only its neighbourhood (two steps either
  way; − and + in the orange chip change that). Press Esc or ✕ to go back.
* **Back** (or Backspace) undoes the last open, close or neighbourhood.
* **Find function**: highlight matches (and the boxes holding them); press
  Enter to open the right box and jump to the function.
* **Zoom** with the buttons in the graph's corner, Ctrl/⌘ + scroll, or a
  pinch; plain scrolling moves the page. Graphs too big to read whole open
  zoomed in on their busiest function; ⤢ fits everything. Pass
  `scroll_zoom = TRUE` to zoom with the plain wheel (as `funtangle_app()` does).
* **Group**: by file, by cluster, or none (every function). `auto` groups
  packages of more than 80 functions.
* **Layout**: `auto` uses a layered `dagre` layout when every function is
  shown and for neighbourhoods, and the force-directed `fcose` for maps and
  graphs above 250 functions.
* **Colour**: colour functions by type (default), cyclomatic complexity,
  tests, unused, or coverage (when you pass covr results). The legend under
  the graph explains the colours.
* **View: functions / files**: *files* shows one box per R script, with
  lines between scripts as thick as the number of call sites. Click a file
  for its functions and the files it calls into and is called from.
* **View** menu: toggle the grey dependency boxes, functions with no calls,
  and all hub and dependency arrows at once; open or close every box.

Node styles: filled blue = exported, white = internal, thick border = generic,
dashed border = method, cut corners = S4, barrel = R6 method, double border =
recursive, dotted teal arrow = dispatch from a generic to a method. Box height
grows with lines of code.

## Big packages

A package with a few hundred functions opens as a map of its source files.
Here is ggdist (434 functions) with `util.R` selected: the files that call
into it are highlighted, and the panel lists them by number of calls. The
dependencies sit in a band on the right.

![ggdist drawn as a map of 55 source files. util.R is selected and the
files calling into it are highlighted. Dependencies are grey boxes in a
column on the right](man/figures/ggdist-map.png)

| ggdist 3.3.3, drawn as | Boxes | Arrows | Crossing arrows |
|---|--:|--:|--:|
| every function and dependency function | 595 | 1,230 | 29,906 |
| every function, hub and dependency arrows quiet | 457 | 490 | 1,633 |
| map of files (default) | 78 | 87 | 134 |
| map of clusters | 48 | 43 | 45 |

## Try it on the example package

funtangle ships the source of *shapes*, a small package with one of
everything it looks for: S3 generics and methods, an S4 class, two R6
classes (one inheriting from the other), function factories, a complex
function, dead code and tests. It also ships the coverage covr measured for
those tests, so you can see every view without running anything:

```r
library(tidygraph)

shapes <- funtangle_graph("shapes",
  path = funtangle_example(),
  coverage = funtangle_example("coverage")
)

shapes |>
  mutate(fan_in = centrality_degree(mode = "in", loops = FALSE)) |>
  filter(name %in% c("Canvas$add", "GridCanvas$add", "area", "area.default",
                     "classify", "area_from_radius", "double_size")) |>
  as_tibble() |>
  dplyr::select(name, kind, complexity, fan_in, unused, tested, coverage)
#> # A tibble: 7 × 7
#>   name             kind       complexity fan_in unused tested   coverage
#>   <chr>            <chr>           <int>  <dbl> <lgl>  <chr>       <dbl>
#> 1 Canvas$add       r6_method           1      1 FALSE  indirect      100
#> 2 GridCanvas$add   r6_method           1      0 FALSE  none            0
#> 3 area             s3_generic          1      4 FALSE  direct        100
#> 4 area.default     s3_method           1      1 FALSE  indirect        0
#> 5 classify         function            9      1 FALSE  none            0
#> 6 area_from_radius function            1      1 TRUE   none            0
#> 7 double_size      function            1      0 FALSE  none           NA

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

## The network

`funtangle_graph()` builds the network and can be used on its own. It is a
tidygraph `tbl_graph`, so dplyr verbs, tidygraph's algorithms and ggraph all
work on it:

```r
g <- funtangle_graph("shapes", path = funtangle_example())
g
#> # funtangle function graph: shapes 0.1.0 (local source)
#> # A tbl_graph: 38 nodes and 31 edges
#> #
#> # A rooted forest with 7 trees
#> #
#> # Node Data: 38 × 23 (active)
#>   name            package internal kind  exported file   line   loc n_args args 
#>   <chr>           <chr>   <lgl>    <chr> <lgl>    <chr> <int> <int>  <int> <chr>
#> 1 Canvas$initial… shapes  TRUE     r6_m… TRUE     canv…     6     3      0 ""   
#> 2 Canvas$add      shapes  TRUE     r6_m… TRUE     canv…     9     5      1 "sha…
#> 3 Canvas$total_a… shapes  TRUE     r6_m… TRUE     canv…    14     3      0 ""   
#> # ℹ 35 more rows
#> # ℹ 13 more variables: complexity <int>, unused <lgl>, tested <chr>,
#> #   coverage <dbl>, generic <chr>, class <chr>, dispatched_from <chr>,
#> #   r6_class <chr>, visibility <chr>, defined_by <chr>, created_by <chr>,
#> #   topic <chr>, code <chr>
#> #
#> # Edge Data: 31 × 4
#>    from    to type  weight
#>   <int> <int> <chr>  <int>
#> 1     1     4 call       1
#> 2     2     5 call       1
#> 3     3    30 call       1
#> # ℹ 28 more rows

g |> filter(exported)                                            # nodes are functions
g |> mutate(called = centrality_degree(mode = "in", weights = weight))
g |> activate(edges) |> filter(type == "call", weight > 1)       # edges are calls
```

* **Nodes**: one row per function. `name` is unique (`fun`, `Class$method`,
  `generic,Class`, or `pkg::fun` for a dependency's function, which has
  `internal = FALSE`). Everything about one function is a column: `kind`,
  `exported`, `file`, `line`, `loc`, `n_args`, `args`, `complexity`,
  `unused`, `tested`, `coverage`, `topic`, `code`, ...
* **Edges**: one row per caller and callee. `type` is `"call"`, `"dispatch"`
  (generic to method) or `"external"` (into another package), and `weight` is
  the number of call sites.
* Anything that follows from the network, such as fan-in and fan-out
  (in- and out-degree), is left to tidygraph.
* Package-level information is a graph attribute:
  `igraph::graph_attr(g, "funtangle_package")`.

`funtangle_files()` collapses it to the R scripts:

```r
funtangle_files(g)
#> # funtangle file graph: shapes 0.1.0 (local source)
#> # A tbl_graph: 4 nodes and 2 edges
#> #
#> # A rooted forest with 2 trees
#> #
#> # Node Data: 4 × 7 (active)
#>   name      internal n_functions n_exported   loc mean_complexity max_complexity
#>   <chr>     <lgl>          <int>      <int> <int>           <dbl>          <int>
#> 1 canvas.R  TRUE               7          4    22             1.1              2
#> 2 factorie… TRUE               4          3    10             1                1
#> 3 polygon.R TRUE               5          3    11             1.2              2
#> 4 shapes.R  TRUE              19          8    59             1.5              9
#> #
#> # Edge Data: 2 × 5
#>    from    to type  weight n_pairs
#>   <int> <int> <chr>  <int>   <int>
#> 1     1     4 call       2       2
#> 2     2     4 call       3       3
```

Both can be filtered first and then drawn with `funtangle()`. File names need
the package source, so for an installed package use `prefer_source = TRUE`.

## How packages are analysed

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
`funtangle_graph("mypkg", path = ".", coverage = covr::package_coverage("."))`.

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
