# End to end in a real browser: what the reader sees on screen at the end of
# each step is the data dplyr produced, and the controls do what they say.

test_that("the player draws the right data and its controls work", {
  skip_on_cran()
  skip_if_not(chrome_available(), "Chrome not available")
  skip_if_not_installed("jsonlite")

  d <- na_df()
  anim <- d |> filter(x > 2) |> mutate(y = x * 10) |> arrange(desc(y)) |>
    group_by(g) |> summarise(n = n(), top = max(y)) |> animate()
  file <- tempfile(fileext = ".html")
  htmlwidgets::saveWidget(anim, file, selfcontained = TRUE)
  on.exit(unlink(file), add = TRUE)

  b <- chromote::ChromoteSession$new(width = 1000, height = 800)
  on.exit(b$close(), add = TRUE)
  b$Page$navigate(paste0("file://", normalizePath(file)))
  js <- function(code) {
    res <- b$Runtime$evaluate(code, returnByValue = TRUE)
    expect_null(res$exceptionDetails, label = code)
    res$result$value
  }
  api <- "document.querySelector('.animatedplyr2').animatedplyr2"
  for (i in 1:50) {
    if (isTRUE(js(paste0("!!(", api, ")")))) break
    Sys.sleep(0.1)
  }
  snap <- function() jsonlite::fromJSON(js(paste0("JSON.stringify(", api, ".snapshot())")),
                                        simplifyVector = FALSE)
  state <- function() jsonlite::fromJSON(js(paste0("JSON.stringify(", api, ".state())")))

  st <- state()
  expect_identical(st$steps, 6L)
  expect_identical(c(st$step, st$frame), c(0L, 0L))

  # last frame of every step == the real output (as drawn), read from the DOM
  outs <- pipeline_steps(anim)
  for (k in 1:5) {
    js(sprintf("%s.go(%d, -1)", api, k))
    s <- snap()
    p <- anim$x$steps[[k + 1]]
    expect_identical(unlist(s$cols), unlist(p$after$cols))
    truth <- as.data.frame(ungroup(outs[[k + 1]]))
    ids <- vapply(p$after$rows, function(r) r$id, 1L)
    for (j in seq_along(ids)) {
      shown <- vapply(s$rows[[j]], function(v) v %||% NA_character_, "")
      expect_identical(shown, unname(vapply(unlist(p$after$cols),
                                            function(cn) fmt(truth[[cn]][ids[j]]), "")))
    }
    expect_match(s$status, paste0("Step ", k, " of 5"))
    expect_match(s$current, steps_of(anim)[[k]]$code, fixed = TRUE)
    expect_match(s$status, paste0(nrow(outs[[k]]), " × ", ncol(outs[[k]])), fixed = TRUE)
  }

  # first frame of a step == its input
  js(sprintf("%s.go(1, 0)", api))
  expect_length(snap()$rows, nrow(d))

  click <- function(label) js(sprintf(
    "Array.from(document.querySelectorAll('.ap2-btn')).find(function(b){return b.title==='%s'}).click()", label))
  click("Next transformation"); expect_identical(state()$step, 2L)
  click("Previous transformation"); expect_identical(state()$step, 1L)
  click("Next frame"); expect_identical(state()$frame, 1L)
  click("Previous frame"); expect_identical(state()$frame, 0L)
  click("Restart from the first step")
  expect_identical(c(state()$step, state()$frame), c(0L, 0L))

  # speed, then play to the end and stop there
  js("var s=document.querySelector('.ap2-speed select'); s.value='3'; s.dispatchEvent(new Event('change'))")
  click("Play or pause")
  expect_true(state()$playing)
  click("Play or pause")
  expect_false(state()$playing)
  click("Play or pause")
  total <- sum(state()$frames)
  for (i in 1:200) { if (!state()$playing) break; Sys.sleep(0.25) }
  st <- state()
  expect_false(st$playing)
  expect_identical(st$step, 5L)
  expect_identical(st$frame, st$frames[6] - 1L)

  # the Data tab shows an intermediate data set with its true dimensions
  js(sprintf("%s.go(2, 0)", api))
  js("document.querySelectorAll('.ap2-tabs .ap2-tab')[1].click()")
  cap <- js("document.querySelector('.ap2-datacap').textContent")
  expect_match(cap, paste0(nrow(outs[[3]]), " × ", ncol(outs[[3]])), fixed = TRUE)
  expect_identical(js("document.querySelectorAll('.ap2-datatable tbody tr').length"),
                   nrow(outs[[3]]))
})

test_that("a join draws its other table beside the data, then the result alone", {
  skip_on_cran()
  skip_if_not(chrome_available(), "Chrome not available")
  skip_if_not_installed("jsonlite")

  look <- data.frame(grade = c("A", "B", "D"), label = c("top", "mid", NA))
  anim <- toy_df() |> inner_join(look, by = "grade") |> animate()
  file <- tempfile(fileext = ".html")
  htmlwidgets::saveWidget(anim, file, selfcontained = TRUE)
  on.exit(unlink(file), add = TRUE)
  b <- chromote::ChromoteSession$new(width = 1000, height = 800)
  on.exit(b$close(), add = TRUE)
  b$Page$navigate(paste0("file://", normalizePath(file)))
  js <- function(code) {
    res <- b$Runtime$evaluate(code, returnByValue = TRUE)
    expect_null(res$exceptionDetails, label = code)
    res$result$value
  }
  api <- "document.querySelector('.animatedplyr2').animatedplyr2"
  for (i in 1:50) {
    if (isTRUE(js(paste0("!!(", api, ")")))) break
    Sys.sleep(0.1)
  }
  snap <- function() jsonlite::fromJSON(js(paste0("JSON.stringify(", api, ".snapshot())")),
                                        simplifyVector = FALSE)
  expect_length(snap()$others, 0)          # the starting data: one table
  js(sprintf("%s.go(1, 2)", api))          # the "mark" frame
  o <- snap()$others
  expect_length(o, 1)
  expect_identical(o[[1]]$code, "look")
  expect_identical(unlist(o[[1]]$cols), c("grade", "label"))
  expect_identical(o[[1]]$rows, list(list("A", "top"), list("B", "mid"), list("D", NULL)))
  expect_identical(unlist(o[[1]]$states), c("keep", "keep", "unused"))
  js(sprintf("%s.go(1, -1)", api))         # the result
  s <- snap()
  expect_length(s$others, 0)
  expect_identical(unlist(s$cols), c("id", "score", "grade", "label"))
  expect_length(s$rows, 5)
})
