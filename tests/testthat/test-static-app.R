test_that("packaged static app is available", {
  path <- system.file(
    "static",
    "mergeGridR.html",
    package = "mergeGridR",
    mustWork = TRUE
  )

  html <- paste(readLines(path, warn = FALSE), collapse = "\n")

  expect_true(grepl('data-mergegridr-static="true"', html, fixed = TRUE))
  expect_true(grepl("window.mergeGridRStaticEngine", html, fixed = TRUE))
  expect_true(grepl("runFixtures", html, fixed = TRUE))
  expect_true(grepl("mergeGridR-static-v1", html, fixed = TRUE))
  expect_true(grepl("high-score-preview", html, fixed = TRUE))
  expect_true(grepl("fullColumnRejected", html, fixed = TRUE))
  expect_true(grepl("dynamicSpawnCap", html, fixed = TRUE))
  expect_true(grepl("byproductCascadeMerge", html, fixed = TRUE))
  expect_true(grepl("repeatedGlobalCascade", html, fixed = TRUE))
  expect_true(grepl("globalCascadeOrder", html, fixed = TRUE))
  expect_true(grepl("function findGlobalMerge", html, fixed = TRUE))
  expect_true(grepl("gameOver", html, fixed = TRUE))
  expect_true(grepl("continueClearsRows", html, fixed = TRUE))
  expect_true(grepl("continueMaxObserved", html, fixed = TRUE))
  expect_true(grepl("continueExhausted", html, fixed = TRUE))
  expect_true(grepl("function continueGame", html, fixed = TRUE))
  expect_true(grepl("function renderNextTiles", html, fixed = TRUE))
  expect_true(grepl('id="continueGame"', html, fixed = TRUE))
  expect_true(grepl("maxContinues: 3", html, fixed = TRUE))
  expect_true(grepl("continueClearRows: 3", html, fixed = TRUE))
  expect_true(grepl('class="game-header"', html, fixed = TRUE))
  expect_true(grepl('class="header-preview"', html, fixed = TRUE))
  expect_true(grepl('<option value="weighted_high">Weighted high</option>',
                    html, fixed = TRUE))
  expect_true(grepl('["weighted", "weighted_high", "uniform"]',
                    html, fixed = TRUE))
  expect_true(grepl("config.spawnDistribution === \"weighted_high\"",
                    html, fixed = TRUE))
  expect_true(grepl("min-height: 44px;", html, fixed = TRUE))
  expect_true(grepl("min-height: 38px;", html, fixed = TRUE))
  expect_true(grepl("max-width: var(--preview-tile-max, 30%);",
                    html, fixed = TRUE))
  expect_true(grepl("boardWidth * 0.3", html, fixed = TRUE))
  expect_true(grepl("justify-content: center;", html, fixed = TRUE))
  expect_true(grepl("width: min(100%, calc((100vh - 185px) * 5 / 7));",
                    html, fixed = TRUE))
  expect_true(grepl("max-height: calc(100vh - 185px);", html, fixed = TRUE))
  expect_false(grepl("min-height: 420px;", html, fixed = TRUE))

  next_pos <- regexpr('id="nextRow"', html, fixed = TRUE)[[1L]]
  board_pos <- regexpr('id="boardWrap"', html, fixed = TRUE)[[1L]]
  aside_pos <- regexpr('<aside class="panel side-panel">', html, fixed = TRUE)[[1L]]
  expect_gt(next_pos, 0L)
  expect_gt(board_pos, 0L)
  expect_gt(aside_pos, 0L)
  expect_lt(next_pos, board_pos)
  expect_lt(next_pos, aside_pos)

  side_panel <- substr(html, aside_pos, regexpr("</aside>", html, fixed = TRUE)[[1L]])
  expect_false(grepl('id="nextRow"', side_panel, fixed = TRUE))
  expect_false(grepl(">Next</div>", side_panel, fixed = TRUE))

  preview_update_pos <- regexpr("renderNextTiles(out.nextTiles);",
                                html, fixed = TRUE)[[1L]]
  play_frames_pos <- regexpr("playFrames(out.animation.frames, out);",
                             html, fixed = TRUE)[[1L]]
  expect_gt(preview_update_pos, 0L)
  expect_gt(play_frames_pos, 0L)
  expect_lt(preview_update_pos, play_frames_pos)
})

test_that("pkgdown static app asset mirrors the packaged static app", {
  package_asset <- system.file(
    "static",
    "mergeGridR.html",
    package = "mergeGridR",
    mustWork = TRUE
  )
  pkgdown_asset <- system.file(
    "pkgdown",
    "assets",
    "static",
    "mergeGridR.html",
    package = "mergeGridR",
    mustWork = TRUE
  )

  expect_true(file.exists(package_asset))
  expect_true(file.exists(pkgdown_asset))
  expect_equal(
    readBin(pkgdown_asset, what = "raw", n = as.integer(file.info(pkgdown_asset)$size)),
    readBin(package_asset, what = "raw", n = as.integer(file.info(package_asset)$size))
  )

  source_pkgdown_asset <- c(
    file.path(getwd(), "pkgdown/assets/static/mergeGridR.html"),
    file.path(getwd(), "..", "mergeGridR", "pkgdown/assets/static/mergeGridR.html"),
    test_path("../../pkgdown/assets/static/mergeGridR.html")
  )
  source_pkgdown_asset <- source_pkgdown_asset[file.exists(source_pkgdown_asset)]
  if (length(source_pkgdown_asset)) {
    source_pkgdown_asset <- source_pkgdown_asset[[1L]]
    expect_equal(
      readBin(source_pkgdown_asset, what = "raw",
              n = as.integer(file.info(source_pkgdown_asset)$size)),
      readBin(package_asset, what = "raw",
              n = as.integer(file.info(package_asset)$size))
    )
  }
})

test_that("README and standalone vignette embed the published applet", {
  source_file <- function(path) {
    candidates <- c(
      file.path(getwd(), path),
      file.path(getwd(), "..", path),
      file.path(getwd(), "..", "mergeGridR", path),
      test_path("../../", path)
    )
    candidates <- candidates[file.exists(candidates)]
    if (!length(candidates)) {
      skip(paste("source file is not available:", path))
    }
    candidates[[1L]]
  }

  readme <- paste(readLines(source_file("README.Rmd"), warn = FALSE),
                  collapse = "\n")
  vignette <- paste(
    readLines(source_file("vignettes/standalone-applet.Rmd"), warn = FALSE),
    collapse = "\n"
  )

  expect_true(grepl('src="static/mergeGridR.html"', readme, fixed = TRUE))
  expect_true(grepl(
    "https://fbertran.github.io/mergeGridR/static/mergeGridR.html",
    readme,
    fixed = TRUE
  ))
  expect_true(grepl("GitHub", readme, fixed = TRUE))
  expect_true(grepl('src="../static/mergeGridR.html"', vignette, fixed = TRUE))
  expect_true(grepl(
    "https://fbertran.github.io/mergeGridR/static/mergeGridR.html",
    vignette,
    fixed = TRUE
  ))
})

test_that("export_static_app writes the standalone HTML file", {
  out <- tempfile(fileext = ".html")

  result <- export_static_app(out)
  expect_equal(result, normalizePath(out, winslash = "/", mustWork = TRUE))
  expect_true(file.exists(out))

  html <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_true(grepl('data-mergegridr-static="true"', html, fixed = TRUE))
  expect_true(grepl("function dropTile", html, fixed = TRUE))
  expect_true(grepl("function continueGame", html, fixed = TRUE))
  expect_true(grepl("window.mergeGridRStaticEngine", html, fixed = TRUE))
})

test_that("export_static_app protects existing files by default", {
  out <- tempfile(fileext = ".html")
  writeLines("placeholder", out, useBytes = TRUE)

  expect_error(export_static_app(out), "already exists")
  expect_equal(readLines(out, warn = FALSE), "placeholder")

  result <- export_static_app(out, overwrite = TRUE)
  expect_equal(result, normalizePath(out, winslash = "/", mustWork = TRUE))
  expect_true(file.info(out)$size > 1000)
})

test_that("export_static_app accepts an existing output directory", {
  out_dir <- tempfile("mergeGridR-static-dir-")
  dir.create(out_dir)

  result <- export_static_app(out_dir)
  expect_equal(
    result,
    normalizePath(file.path(out_dir, "mergeGridR-static.html"),
                  winslash = "/", mustWork = TRUE)
  )
})

test_that("export_static_app validates scalar inputs", {
  expect_error(export_static_app(), "path")
  expect_error(export_static_app(character()), "path")
  expect_error(export_static_app(NA_character_), "path")
  expect_error(export_static_app(tempfile(), overwrite = NA), "overwrite")
})

test_that("standalone browser engine fixtures pass when node is available", {
  node <- Sys.which("node")
  skip_if(!nzchar(node), "node is not available")

  path <- system.file(
    "static",
    "mergeGridR.html",
    package = "mergeGridR",
    mustWork = TRUE
  )
  html <- paste(readLines(path, warn = FALSE), collapse = "\n")
  start <- regexpr("    const VERSION = ", html, fixed = TRUE)[[1L]]
  end <- regexpr("    const refs = {", html, fixed = TRUE)[[1L]]
  expect_gt(start, 0L)
  expect_gt(end, start)

  engine <- substr(html, start, end - 1L)
  script <- tempfile(fileext = ".js")
  writeLines(
    c(
      "const window = {};",
      engine,
      "const result = window.mergeGridRStaticEngine.runFixtures();",
      "if (!result.all) {",
      "  console.error(JSON.stringify(result));",
      "  process.exit(1);",
      "}",
      "console.log(JSON.stringify(result));"
    ),
    script,
    useBytes = TRUE
  )

  output <- system2(node, script, stdout = TRUE, stderr = TRUE)
  status <- attr(output, "status")
  if (is.null(status)) {
    status <- 0L
  }
  expect_equal(status, 0L)
  expect_true(any(grepl('"all":true', output, fixed = TRUE)))
})
