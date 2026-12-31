# t test ---------------

x <- t.test(1:3, c(1, 1:3))
test_that("get_data.t-test", {
  expect_identical(colnames(get_data(x)), c("x", "y"))
  expect_equal(
    get_data(x)$x,
    c(1, 2, 3, 1, 1, 2, 3),
    ignore_attr = TRUE
  )
  expect_equal(
    get_data(x)$y,
    c(1, 1, 1, 2, 2, 2, 2),
    ignore_attr = TRUE
  )
})

test_that("find_formula.t-test", {
  x <- t.test(mpg ~ vs, data = mtcars)
  expect_null(find_formula(x))
  expect_silent(find_formula(x))
})

test_that("model_info.t-test", {
  expect_true(model_info(x)$is_ttest)
})

# One sample
test_that("get_data.t-test, one-sample", {
  tt1 <- t.test(mtcars$mpg)
  tt2 <- t.test(mtcars$mpg ~ 1)
  expect_equal(
    head(get_data(tt1)$mpg),
    c(21, 21, 22.8, 21.4, 18.7, 18.1)
  )
  expect_identical(nrow(get_data(tt1)), 32L)
  expect_equal(
    head(get_data(tt2)$mpg),
    c(21, 21, 22.8, 21.4, 18.7, 18.1)
  )
  expect_identical(nrow(get_data(tt2)), 32L)
  expect_true(model_info(tt1)$is_ttest)
  expect_true(model_info(tt2)$is_ttest)
  expect_silent(get_data(tt1))
})

# Two sample
test_that("get_data.t-test, two-sample", {
  tt3 <- t.test(mtcars$mpg ~ mtcars$am)
  tt4 <- t.test(mtcars$mpg[mtcars$am == 0], mtcars$mpg[mtcars$am == 1])
  expect_identical(colnames(get_data(tt3)), c("x", "y"))
  expect_identical(nrow(get_data(tt3)), 32L)
  expect_equal(
    head(get_data(tt3)$x),
    c(21, 21, 22.8, 21.4, 18.7, 18.1)
  )
  expect_equal(
    head(get_data(tt3)$y),
    c(2, 2, 2, 1, 1, 1),
    ignore_attr = TRUE
  )

  expect_identical(colnames(get_data(tt4)), c("x", "y"))
  expect_identical(nrow(get_data(tt4)), 32L)
  expect_equal(
    head(get_data(tt3)$x),
    c(21, 21, 22.8, 21.4, 18.7, 18.1)
  )
  expect_equal(
    head(get_data(tt3)$y),
    c(2, 2, 2, 1, 1, 1),
    ignore_attr = TRUE
  )

  expect_true(model_info(tt3)$is_ttest)
  expect_true(model_info(tt4)$is_ttest)
})

# # Paired

# mcnemar test ---------------

dat <<- matrix(
  c(794, 86, 150, 570),
  nrow = 2,
  dimnames = list(
    "1st Survey" = c("Approve", "Disapprove"),
    "2nd Survey" = c("Approve", "Disapprove")
  )
)
m <- mcnemar.test(dat)
test_that("get_data.mcnemar", {
  expect_equal(
    get_data(m),
    structure(
      c(794, 86, 150, 570),
      dim = c(2L, 2L),
      dimnames = list(
        `1st Survey` = c("Approve", "Disapprove"),
        `2nd Survey` = c("Approve", "Disapprove")
      ),
      class = "table"
    ),
    ignore_attr = TRUE
  )
})

test_that("model_info.mcnemar-test", {
  expect_true(model_info(m)$is_chi2test)
  expect_true(model_info(m)$is_xtab)
})


# fisher test ---------------

TeaTasting <<-
  matrix(
    c(3, 1, 1, 3),
    nrow = 2,
    dimnames = list(
      Guess = c("Milk", "Tea"),
      Truth = c("Milk", "Tea")
    )
  )
m <- fisher.test(TeaTasting, alternative = "greater")
test_that("get_data.fisher", {
  expect_equal(
    get_data(m),
    structure(
      c(3, 1, 1, 3),
      dim = c(2L, 2L),
      dimnames = list(
        Guess = c("Milk", "Tea"),
        Truth = c("Milk", "Tea")
      ),
      class = "table"
    ),
    ignore_attr = TRUE
  )
})

test_that("model_info.fisher-test", {
  expect_true(model_info(m)$is_chi2test)
  expect_true(model_info(m)$is_xtab)
})


# friedmann test ---------------

wb <<- aggregate(
  warpbreaks$breaks,
  by = list(
    w = warpbreaks$wool,
    t = warpbreaks$tension
  ),
  FUN = mean
)
m <- friedman.test(wb$x, wb$w, wb$t)
test_that("get_data.freedman", {
  expect_equal(
    get_data(m),
    data.frame(
      x = c(
        44.5555555555556,
        28.2222222222222,
        24,
        28.7777777777778,
        24.5555555555556,
        18.7777777777778
      ),
      w = c(1L, 2L, 1L, 2L, 1L, 2L),
      t = c(1L, 1L, 2L, 2L, 3L, 3L)
    ),
    tolerance = 1e-3,
    ignore_attr = TRUE
  )
})

test_that("model_info.friedman-test", {
  expect_true(model_info(m)$is_ranktest)
})


# shapiro test ---------------

set.seed(123)
m <- shapiro.test(rnorm(10, mean = 5, sd = 3))
test_that("get_data.freedman", {
  expect_equal(
    get_data(m),
    data.frame(
      x = c(
        8.67224539231838,
        6.07944148117209,
        6.20231435178216,
        5.33204814783536,
        3.33247659573778,
        10.3607394104092,
        6.49355143468772,
        -0.899851469888914,
        7.10406770469106,
        3.5816257768162
      )
    ),
    tolerance = 1e-3,
    ignore_attr = TRUE
  )
})

test_that("model_info.shapiro-test", {
  expect_true(model_info(m)$is_variancetest)
  expect_identical(model_info(m)$family, "shapiro")
  expect_silent(model_info(m))
})


# kruskal test ---------------

set.seed(123)
d <<- data.frame(
  x = sample(1:8, 50, TRUE),
  y = sample(1:3, 50, TRUE)
)

test_that("model_info.kruskal-test", {
  k1 <- kruskal.test(x ~ y, data = d)
  expect_null(get_data(k1))
  k2 <- kruskal.test(list(d$x, d$y))
  out <- get_data(k2)
  # fmt: skip
  expect_identical(
    out,
    list(
      x1 = c(
        7L, 7L, 3L, 6L, 3L, 2L, 2L, 6L, 3L, 5L, 4L, 6L, 6L,
        1L, 2L, 3L, 8L, 5L, 3L, 3L, 1L, 4L, 1L, 1L, 5L, 3L, 8L, 2L, 7L,
        2L, 1L, 6L, 3L, 4L, 6L, 1L, 3L, 7L, 5L, 4L, 7L, 8L, 2L, 5L, 7L,
        1L, 1L, 2L, 7L, 3L
      ),
      x2 = c(
        1L, 3L, 1L, 3L, 2L, 1L, 2L, 1L, 1L,
        3L, 1L, 2L, 1L, 1L, 3L, 1L, 2L, 1L, 3L, 1L, 3L, 2L, 3L, 2L, 2L,
        3L, 2L, 2L, 3L, 3L, 1L, 2L, 2L, 1L, 2L, 1L, 1L, 2L, 3L, 3L, 1L,
        2L, 1L, 2L, 1L, 3L, 3L, 2L, 3L, 1L
      )
    )
  )
})


# BSDA -------

test_that("model_info.BSDA-test", {
  skip_if_not_installed("BSDA")
  m <- suppressWarnings(BSDA::tsum.test(
    mean.x = 5.6,
    s.x = 2.1,
    n.x = 16,
    mu = 4.9,
    alternative = "greater"
  ))
  expect_true(model_info(m)$is_ttest)
  expect_identical(model_info(m)$family, "gaussian")

  # z-test
  x <- c(7.8, 6.6, 6.5, 7.4, 7.3, 7.0, 6.4, 7.1, 6.7, 7.6, 6.8)
  y <- c(4.5, 5.4, 6.1, 6.1, 5.4, 5.0, 4.1, 5.5)
  m <- suppressWarnings(BSDA::zsum.test(
    mean(x),
    sigma.x = 0.5,
    n.x = 11,
    mean(y),
    sigma.y = 0.5,
    n.y = 8,
    mu = 2
  ))
  expect_false(model_info(m)$is_ttest)
  expect_true(model_info(m)$is_ztest)
  expect_identical(model_info(m)$family, "gaussian")
})

# variable names that contain "and" or "by" ---------------

test_that("get_data.htest, variable names that contain 'and' or 'by'", {
  # get_data() evaluates the data name in the global environment
  vars <- list(
    standby = c(1.83, 0.5, 1.62, 2.48, 1.68, 1.88, 1.55, 3.06, 1.3),
    brand = c(0.878, 0.647, 0.598, 2.05, 1.06, 1.29, 1.06, 3.14, 1.29),
    brand_table = table(mtcars$am, mtcars$vs)
  )
  vars$sample1 <- vars$standby
  vars$sample2 <- vars$brand
  list2env(vars, envir = globalenv())
  on.exit(rm(list = names(vars), envir = globalenv()))

  out <- get_data(t.test(standby, brand))
  expect_false(is.null(out))
  expect_equal(out, get_data(t.test(sample1, sample2)), ignore_attr = TRUE)
  expect_equal(
    get_data(wilcox.test(standby, brand, paired = TRUE, exact = FALSE)),
    get_data(wilcox.test(sample1, sample2, paired = TRUE, exact = FALSE)),
    ignore_attr = TRUE
  )
  expect_equal(
    get_data(chisq.test(brand_table)),
    brand_table,
    ignore_attr = TRUE
  )
})

test_that("get_data.htest, stored Pair objects (#1454)", {
  skip_if(getRversion() < "4.0.0")
  dat <<- data.frame(
    pre = c(0.7, -1.6, -0.2, -1.2, -0.1, 3.4),
    post = c(1.9, 0.8, 1.1, 0.1, -0.3, 4.4)
  )
  dat$both <<- Pair(dat$pre, dat$post)
  both <<- dat$both
  on.exit(rm(list = c("dat", "both"), envir = globalenv()))
  expected <- data.frame(
    x = c(dat$pre, dat$post),
    y = factor(rep(1:2, each = 6))
  )
  for (test in c(t.test, wilcox.test)) {
    expect_equal(get_data(test(Pair(dat$pre, dat$post) ~ 1)), expected, tolerance = 1e-6)
    expect_equal(get_data(test(both ~ 1)), expected, tolerance = 1e-6)
    expect_equal(get_data(test(dat$both ~ 1)), expected, tolerance = 1e-6)
  }

  # an object of a function
  fun <- function(test) {
    local_pair <- Pair(c(1, 3, 2, 5), c(2, 5, 4, 4.5))
    get_data(test(local_pair ~ 1))
  }
  expected <- data.frame(x = c(1, 3, 2, 5, 2, 5, 4, 4.5), y = factor(rep(1:2, each = 4)))
  expect_equal(fun(t.test), expected, tolerance = 1e-6)
  expect_equal(fun(wilcox.test), expected, tolerance = 1e-6)
})

test_that("get_data.htest reproduces Welch and pooled t-tests with unequal variances", {
  left <- c(1, 2, 3)
  right <- c(1, 5, 9, 13, 17)
  expected <- data.frame(
    x = c(left, right),
    y = factor(rep(1:2, c(length(left), length(right))))
  )

  expect_identical(get_data(t.test(left, right, var.equal = FALSE)), expected)
  expect_identical(get_data(t.test(left, right, var.equal = TRUE)), expected)
})

# objects with the same name ---------------

test_that("get_data.htest uses the data of the test, and no object with the same name", {
  other <- list(
    score = c(100, 101, 103, 99, 98, 102, 97, 105),
    group = rep(c("a", "b"), 4),
    counts = as.table(matrix(1:4, 2)),
    dat = data.frame(score = 1:8, group = rep(1:2, 4))
  )
  list2env(other, envir = globalenv())
  on.exit(rm(list = names(other), envir = globalenv()))

  tests <- alist(
    t.test(score, mu = 5),
    t.test(score ~ group),
    t.test(score[group == "x"], score[group == "y"], paired = TRUE),
    t.test(dat$score, dat$other, var.equal = TRUE),
    wilcox.test(score, mu = 5, exact = FALSE),
    wilcox.test(dat$score, dat$other, exact = FALSE),
    kruskal.test(score, group),
    kruskal.test(list(score, score[-1] + 2)),
    chisq.test(counts, correct = FALSE),
    fisher.test(counts),
    mcnemar.test(counts),
    shapiro.test(score)
  )
  fun <- function() {
    score <- c(4.1, 5.6, 3.9, 7.2, 6.6, 5.1, 9.3, 5.8)
    group <- rep(c("x", "y"), each = 4)
    counts <- as.table(matrix(c(12, 5, 7, 9), 2))
    dat <- data.frame(score = score, other = rev(score) + 1)
    values <- list(
      score,
      score,
      score,
      c(score, rev(score) + 1),
      score,
      c(score, rev(score) + 1),
      score,
      list(x1 = score, x2 = score[-1] + 2),
      counts,
      counts,
      counts,
      score
    )
    for (i in seq_along(tests)) {
      out <- get_data(suppressWarnings(eval(tests[[i]])))
      if (is.data.frame(out)) {
        out <- out[[1]]
      }
      expect_equal(out, values[[i]], ignore_attr = TRUE, info = deparse(tests[[i]]))
    }
  }
  fun()
})

test_that("get_data.htest returns no data that does not reproduce the test", {
  assign("score", c(100, 101, 103, 99, 98), envir = globalenv())
  on.exit(rm("score", envir = globalenv()))
  fun <- function() {
    score <- c(4.1, 5.6, 3.9, 7.2)
    t.test(score)
  }
  expect_null(get_data(fun()))
  expect_null(get_data(t.test(rnorm(10))))

  # the data name is no code
  expect_null(get_data(prop.trend.test(c(15, 12, 5), c(30, 30, 30))))
})
