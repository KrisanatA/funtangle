test_that("pak-style specs are parsed", {
  s <- parse_spec("dplyr")
  expect_equal(s$source, "auto")
  expect_equal(s$package, "dplyr")

  s <- parse_spec("praise@1.0.0")
  expect_equal(s$source, "cran")
  expect_equal(s$version, "1.0.0")

  s <- parse_spec("bioc::Biobase")
  expect_equal(s$source, "bioc")
  expect_equal(s$package, "Biobase")

  s <- parse_spec("universe::r-lib/cli")
  expect_equal(s$source, "universe")
  expect_equal(s$owner, "r-lib")
  expect_equal(s$package, "cli")

  s <- parse_spec("lewinfox/foodwebr")
  expect_equal(s$source, "github")
  expect_equal(s$repo, "lewinfox/foodwebr")
  expect_true(is.na(s$package))

  s <- parse_spec("github::owner/repo/pkg/sub@v1.2")
  expect_equal(s$repo, "owner/repo")
  expect_equal(s$subdir, "pkg/sub")
  expect_equal(s$ref, "v1.2")

  expect_equal(parse_spec("x", version = "1.0")$source, "cran")
})

test_that("bad specs are rejected", {
  expect_error(parse_spec("foo::bar"), "Unknown source prefix")
  expect_error(parse_spec("bioc::x", source = "cran"), "contradicts")
  expect_error(parse_spec("a/b", source = "cran"), "GitHub")
})

test_that("archives with paths outside the target are refused", {
  skip_on_os("windows")
  root <- withr::local_tempdir()
  src <- file.path(root, "src")
  dir.create(file.path(src, "pkg"), recursive = TRUE)
  writeLines("x", file.path(src, "pkg", "DESCRIPTION"))
  writeLines("evil", file.path(root, "evil.txt"))

  ok <- file.path(root, "ok.tar.gz")
  suppressWarnings(withr::with_dir(src, utils::tar(ok, "pkg", compression = "gzip", tar = "internal")))
  out <- file.path(root, "out")
  suppressWarnings(safe_untar(ok, out))
  expect_true(file.exists(file.path(out, "pkg", "DESCRIPTION")))

  bad <- file.path(root, "bad.tar.gz")
  suppressWarnings(withr::with_dir(src, utils::tar(bad, c("pkg", "../evil.txt"), compression = "gzip", tar = "internal")))
  expect_error(safe_untar(bad, file.path(root, "out2")), "unsafe paths")
  expect_false(dir.exists(file.path(root, "out2", "pkg")))
})

test_that("an installed package's origin is worked out from DESCRIPTION", {
  expect_null(installed_origin(list(Package = "stats", Version = "4.4.0", Priority = "base")))
  o <- installed_origin(list(Package = "glue", Version = "1.7.0", Repository = "CRAN"))
  expect_equal(o[c("source", "version")], list(source = "cran", version = "1.7.0"))
  o <- installed_origin(list(
    Package = "x", Version = "1", RemoteType = "github",
    RemoteUsername = "me", RemoteRepo = "x", RemoteSha = "abc123"
  ))
  expect_equal(o[c("source", "repo", "ref")], list(source = "github", repo = "me/x", ref = "abc123"))
  o <- installed_origin(list(Package = "cli", Version = "3", Repository = "https://r-lib.r-universe.dev"))
  expect_equal(o[c("source", "owner")], list(source = "universe", owner = "r-lib"))
  expect_equal(installed_origin(list(Package = "B", Version = "1", biocViews = "x"))$source, "bioc")
})

test_that("archived CRAN versions and GitHub repositories can be fetched", {
  skip_on_cran()
  skip_if_offline()
  withr::local_options(funtangle.cache_dir = withr::local_tempdir())

  g <- funtangle_graph("zeallot@0.1.0", include_code = FALSE)
  p <- igraph::graph_attr(g, "funtangle_package")
  expect_equal(p$version, "0.1.0")
  expect_match(p$source_detail, "archived")
  expect_true("%<-%" %in% tibble::as_tibble(g)$name)

  g <- funtangle_graph("lewinfox/foodwebr", include_code = FALSE)
  p <- igraph::graph_attr(g, "funtangle_package")
  expect_equal(p$name, "foodwebr")
  expect_equal(p$source, "github")
  expect_true(sum(tibble::as_tibble(g)$internal) > 5)
})
