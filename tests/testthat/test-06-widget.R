# The widget object, its JSON, and how it prints in documents.

anim <- mtcars |> select(mpg, hp, cyl) |> filter(hp > 100) |> group_by(cyl) |>
  summarise(n = n()) |> animate()

test_that("animate() returns an htmlwidget", {
  expect_s3_class(anim, c("animatedplyr2", "htmlwidget"))
  expect_identical(anim$x$pipe, "|>")
  expect_length(anim$x$steps, 5)
  expect_length(anim$x$inspect, 5)
  expect_identical(anim$x$steps[[1]]$kind, "source")
})

test_that("each step carries code, step number and dimensions", {
  s <- anim$x$steps[[3]]
  expect_identical(s$index, 2L)
  expect_identical(s$code, "filter(hp > 100)")
  expect_identical(unlist(s$dims$before), c(32L, 3L))
  expect_identical(unlist(s$dims$after), c(23L, 3L))
  expect_identical(unlist(anim$x$steps[[5]]$groups$before), "cyl")
})

test_that("intermediate data sets are embedded for inspection", {
  ins <- anim$x$inspect[[3]]
  truth <- mtcars |> select(mpg, hp, cyl) |> filter(hp > 100)
  expect_identical(ins$n_rows, 23L)
  expect_identical(unlist(ins$cols), names(truth))
  expect_identical(vapply(ins$rows, function(r) r[[2]], ""), fmt(truth$hp))
  expect_identical(unlist(anim$x$inspect[[4]]$groups), "cyl")
  small <- mtcars |> filter(mpg > 0) |> animate(inspect_rows = 5)
  expect_length(small$x$inspect[[2]]$rows, 5)
  expect_identical(small$x$inspect[[2]]$n_rows, 32L)
})

test_that("single-element arrays stay arrays in JSON", {
  skip_if_not_installed("jsonlite")
  one <- toy_df() |> select(id) |> filter(id == 1) |> animate()
  js <- jsonlite::fromJSON(payload_json(one), simplifyVector = FALSE)
  expect_type(js$steps[[3]]$before$cols, "list")
  expect_length(js$steps[[3]]$after$rows, 1)
  expect_type(js$steps[[3]]$after$rows[[1]]$cells, "list")
  expect_faithful_frames(one)
})

test_that("options reach the player", {
  a <- mtcars |> filter(mpg > 20) |> animate(speed = 2, autoplay = TRUE, height = 500)
  expect_identical(a$x$options$speed, 2)
  expect_true(a$x$options$autoplay)
  expect_identical(a$height, 500)
})

test_that("the widget renders to self-contained HTML with its dependencies", {
  tags <- htmlwidgets:::toHTML(anim)
  deps <- htmltools::findDependencies(tags)
  dep <- Filter(function(d) d$name == "animatedplyr2", deps)
  expect_length(dep, 1)
  expect_setequal(dep[[1]]$script, c("core.js", "player.js"))
  for (f in c("core.js", "player.js", "style.css")) {
    expect_true(nzchar(system.file("htmlwidgets/lib/animatedplyr2", f,
                                   package = "animatedplyr2")))
  }
})

test_that("in an HTML document the animation is placed below its chunk", {
  skip_if_not_installed("rmarkdown")
  skip_if_not(rmarkdown::pandoc_available())
  dir <- withr::local_tempdir()
  rmd <- file.path(dir, "doc.Rmd")
  writeLines(c("---", "output: html_document", "---", "",
               "Before.", "", "```{r, message=FALSE}", "library(dplyr)",
               "library(animatedplyr2)",
               "mtcars |> filter(mpg > 25) |> select(mpg, hp) |> animate()", "```",
               "", "After the chunk."), rmd)
  out <- rmarkdown::render(rmd, quiet = TRUE)
  html <- paste(readLines(out, warn = FALSE), collapse = "\n")
  code_at <- regexpr("select\\(mpg, hp\\)", html)
  widget_at <- regexpr('class="animatedplyr2 html-widget', html)
  after_at <- regexpr("After the chunk", html)
  expect_gt(widget_at, code_at)
  expect_gt(after_at, widget_at)
  expect_match(html, "application/json")
})

test_that("non-HTML documents can fall back to a table of steps", {
  skip_if_not_installed("knitr")
  old <- knitr::opts_knit$get("rmarkdown.pandoc.to")
  knitr::opts_knit$set(rmarkdown.pandoc.to = "latex")
  on.exit(knitr::opts_knit$set(rmarkdown.pandoc.to = old), add = TRUE)
  # knitr screenshots widgets itself when webshot is available; this is the
  # method it falls back to otherwise.
  out <- animatedplyr2:::knit_print.animatedplyr2(anim)
  expect_s3_class(out, "knit_asis")
  expect_match(out, "filter\\(hp > 100\\)")
  expect_match(out, "rows_out")
})
