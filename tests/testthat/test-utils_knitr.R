targets::tar_test("knitr_deps() on a bad report", {
  writeLines(c("```{r}", "1 <-", "```"), "report.Rmd")
  expect_error(knitr_deps("report.Rmd"), class = "tar_condition_validate")
})

targets::tar_test("knitr_deps()", {
  path <- system.file("example_rmd.Rmd", package = "tarchetypes")
  expect_equal(
    sort(knitr_deps(path)),
    sort(
      c("analysis", "data", "data2", "string1", "string2", "string3", "string4")
    )
  )
})

targets::tar_test("walk_call_knitr() finds function dependencies", {
  f <- function() tar_load(x)
  expect_equal(walk_ast(f, walk_call_knitr), "x")
})

targets::tar_test("walk_call_knitr() warns on empty tar_load()", {
  expr <- quote(tar_load())
  expect_warning(
    out <- walk_ast(expr, walk_call_knitr),
    class = "tar_condition_validate"
  )
  expect_equal(out, character(0))
})

targets::tar_test("walk_call_knitr() warns on empty tar_read()", {
  expr <- quote(tar_read())
  expect_warning(
    out <- walk_ast(expr, walk_call_knitr),
    class = "tar_condition_validate"
  )
  expect_equal(out, character(0))
})

targets::tar_test("walk_call_knitr() warns on tidyselect", {
  expr <- quote(tar_load(starts_with("xyz")))
  expect_warning(
    out <- walk_ast(expr, walk_call_knitr),
    class = "tar_condition_validate"
  )
  expect_equal(out, character(0))
})

targets::tar_test("walk_call_knitr() warns on other tidyselect selectors", {
  for (expr in list(
    quote(tar_load(matches("xyz"))),
    quote(tar_load(everything())),
    quote(tar_load(tidyselect::ends_with("xyz")))
  )) {
    expect_warning(
      out <- walk_ast(expr, walk_call_knitr),
      class = "tar_condition_validate"
    )
    expect_equal(out, character(0))
  }
})

targets::tar_test("walk_call_knitr() allows trailing commas", {
  expect_silent(out <- walk_ast(quote(tar_load(c(data, ))), walk_call_knitr))
  expect_equal(out, "data")
  expect_silent(out <- walk_ast(quote(tar_load(c(a, , b))), walk_call_knitr))
  expect_equal(out, c("a", "b"))
  expect_silent(out <- walk_ast(quote(tar_load(c("a", ))), walk_call_knitr))
  expect_equal(out, "a")
  expect_silent(
    out <- walk_ast(quote(tar_read(name = data, )), walk_call_knitr)
  )
  expect_equal(out, "data")
})

targets::tar_test("walk_call_knitr() ignores empty strings", {
  expect_silent(out <- walk_ast(quote(tar_load(c("a", ""))), walk_call_knitr))
  expect_equal(out, "a")
})

targets::tar_test("walk_call_knitr() detects all_of() and any_of()", {
  expect_silent(out <- walk_ast(quote(tar_load(all_of("a"))), walk_call_knitr))
  expect_equal(out, "a")
  expect_silent(
    out <- walk_ast(quote(tar_load(any_of(c("a", "b")))), walk_call_knitr)
  )
  expect_equal(out, c("a", "b"))
  expect_silent(
    out <- walk_ast(
      quote(tar_load(names = tidyselect::all_of(c("a", "b", )))),
      walk_call_knitr
    )
  )
  expect_equal(out, c("a", "b"))
  expect_silent(
    out <- walk_ast(quote(tar_load(c(x, all_of("y")))), walk_call_knitr)
  )
  expect_equal(out, c("x", "y"))
})

targets::tar_test("walk_call_knitr() warns on non-literal all_of()", {
  expect_warning(
    out <- walk_ast(quote(tar_load(all_of(x))), walk_call_knitr),
    class = "tar_condition_validate"
  )
  expect_equal(out, character(0))
  expect_warning(
    out <- walk_ast(
      quote(tar_load(any_of(c("a", paste0("b", 1))))),
      walk_call_knitr
    ),
    class = "tar_condition_validate"
  )
  expect_equal(out, "a")
})
