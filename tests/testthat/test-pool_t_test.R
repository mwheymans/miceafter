find_pkg_root <- function() {
  candidates <- c(".", "../..", "..")
  for (cand in candidates) {
    if (file.exists(file.path(cand, "DESCRIPTION")) &&
        file.exists(file.path(cand, "man", "pool_t_test.Rd"))) {
      return(normalizePath(cand, winslash = "/", mustWork = TRUE))
    }
  }
  NULL
}

load_pool_t_test <- function(pkg_root) {
  if (exists("pool_t_test", mode = "function")) {
    return(get("pool_t_test", mode = "function"))
  }
  testthat::skip_if(is.null(pkg_root), "Package source root not found")
  env <- new.env(parent = globalenv())
  source(file.path(pkg_root, "R", "pool_scalar_RR.R"), local = env)
  source(file.path(pkg_root, "R", "pool_t_test.R"), local = env)
  env$pool_t_test
}

test_that("pool_t_test statistic defaults to FALSE and documentation matches", {
  pkg_root <- find_pkg_root()
  fn <- load_pool_t_test(pkg_root)

  expect_identical(formals(fn)[["statistic"]], FALSE)

  obj <- structure(
    list(
      statistics = list(
        list(estimate = 1.0, se = 0.5, df = 10, groups = c("A", "B")),
        list(estimate = 1.5, se = 0.6, df = 10, groups = c("A", "B"))
      )
    ),
    class = "mistats"
  )

  res_default <- fn(obj)
  expect_false(any(c("statistic", "pval") %in% colnames(res_default)))

  res_with_stat <- fn(obj, statistic = TRUE)
  expect_true(all(c("statistic", "pval") %in% colnames(res_with_stat)))

  if (!is.null(pkg_root)) {
    rd_text <- paste(
      readLines(file.path(pkg_root, "man", "pool_t_test.Rd"), warn = FALSE),
      collapse = " "
    )
    stat_item <- regmatches(
      rd_text,
      regexpr("\\\\item\\{statistic\\}\\{[^}]*\\}", rd_text)
    )
    expect_length(stat_item, 1L)
    expect_match(stat_item, "FALSE \\(default\\)")
    expect_false(grepl("TRUE \\(default\\)", stat_item))

    r_lines <- readLines(file.path(pkg_root, "R", "pool_t_test.R"), warn = FALSE)
    start_idx <- grep("^#'\\s*@param\\s+statistic\\b", r_lines)
    expect_length(start_idx, 1L)
    tail_lines <- r_lines[seq.int(start_idx, length(r_lines))]
    end_rel <- which(
      !grepl("^#'", tail_lines) |
        (seq_along(tail_lines) > 1L & grepl("^#'\\s*@", tail_lines))
    )
    block_end <- if (length(end_rel) > 0L) end_rel[1L] - 1L else length(tail_lines)
    param_block <- paste(tail_lines[seq_len(block_end)], collapse = " ")
    expect_match(param_block, "FALSE \\(default\\)")
    expect_false(grepl("TRUE \\(default\\)", param_block))
  } else {
    rd_db <- tools::Rd_db("miceafter")
    rd_txt <- paste(
      capture.output(tools::Rd2txt(rd_db[["pool_t_test.Rd"]])),
      collapse = "\n"
    )
    stat_txt <- regmatches(
      rd_txt,
      regexpr("(?s)statistic:.*?(?=\\n\\n|\\z)", rd_txt, perl = TRUE)
    )
    expect_length(stat_txt, 1L)
    expect_match(stat_txt, "FALSE \\(default\\)")
    expect_false(grepl("TRUE \\(default\\)", stat_txt))
  }
})
