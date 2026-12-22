test_that("properties of permutations are as expected", {
  set.seed(2000)
  original_document <- unique(as.integer(runif(20, 0, 30)))
  number_permutations <- 1e5
  # Generate permutations
  permutations <- lime:::get_index_permutations(
    original_document,
    number_permutations
  )

  # Expected number of permutations
  expect_length(permutations, number_permutations)

  # First permutation is the original document
  expect_equal(permutations[[1]], original_document)

  # No permutation is larger than the original document
  expect_true(all(lengths(permutations) <= length(original_document)))

  # Permutations doesn't contain duplicates
  expect_true(all(unlist(lapply(permutations, function(x) {
    all(!duplicated(x))
  }))))

  # There is no empty permutation
  expect_true(sum(lengths(permutations) == 0) == 0)
})

test_that("Cosine computation is correct", {
  v <- 5:13
  m <- Matrix::Matrix(1:81, ncol = 9, sparse = TRUE)
  cos <- function(x) crossprod(v, x) / sqrt(crossprod(v) * crossprod(x))
  expect_equal(
    lime:::cosine_distance_vector_to_matrix_rows(v, m),
    apply(m, MARGIN = 1, cos)
  )
})

test_that("there is no empty generated text", {
  generated_documents <- lime:::permute_cases.character(
    cases = "this is a test ",
    n_permutations = 5e3,
    tokenization = default_tokenize,
    keep_word_position = FALSE
  )

  # There is no empty permutation
  expect_true(all(
    sapply(generated_documents$permutations, nchar, USE.NAMES = FALSE) > 0
  ))
})

permute_data <- function(cases, ...) {
  explainer <- lime(
    cases,
    as_regressor(structure(list(), class = "unused")),
    ...
  )
  set.seed(1)
  permute_cases(
    cases,
    100,
    explainer$feature_distribution,
    explainer$bin_continuous,
    explainer$bin_cuts,
    explainer$use_density
  )
}

test_that("data frame permutations keep the types of the columns", {
  cases <- data.frame(
    num = rnorm(50),
    int = sample(1:5, 50, TRUE),
    chr = sample(c("a", "b"), 50, TRUE),
    fac = factor(sample(c("u", "v", "w"), 50, TRUE)),
    lgl = sample(c(TRUE, FALSE), 50, TRUE),
    stringsAsFactors = FALSE
  )

  perm <- permute_data(cases)

  expect_shape(perm, dim = c(50 * 100, 5))
  expect_identical(names(perm), names(cases))
  expect_identical(lapply(perm, class), lapply(cases, class))
  expect_identical(levels(perm$fac), levels(cases$fac))
  expect_in(perm$chr, cases$chr)
})

test_that("the first permutation of each case is the case itself", {
  cases <- iris[c(1, 51, 101), 1:4]

  perm <- permute_data(cases)

  first <- seq(1, by = 100, length.out = 3)
  expect_equal(perm[first, ], cases, ignore_attr = TRUE)
})

test_that("continuous features are permuted within the observed range", {
  cases <- iris[, 1:4]

  binned <- permute_data(cases)
  expect_true(all(binned$Sepal.Length >= min(cases$Sepal.Length)))
  expect_true(all(binned$Sepal.Length <= max(cases$Sepal.Length)))

  normal <- permute_data(cases, bin_continuous = FALSE, use_density = FALSE)
  expect_equal(
    mean(normal$Sepal.Length),
    mean(cases$Sepal.Length),
    tolerance = 0.1
  )

  density <- permute_data(cases[1:30, ], bin_continuous = FALSE)
  expect_shape(density, nrow = 30 * 100)
})

test_that("date columns are repeated rather than permuted", {
  cases <- data.frame(
    x = rnorm(10),
    date = as.Date("2020-01-01") + 0:9
  )
  perm <- permute_data(cases)

  expect_s3_class(perm$date, "Date")
  expect_identical(unique(perm$date[1:100]), cases$date[1])
})

test_that("constant columns are repeated rather than permuted", {
  cases <- data.frame(x = rnorm(10), constant = 3)
  suppressWarnings(perm <- permute_data(cases))

  expect_all_equal(perm$constant, 3)
})

test_that("Default tokenizer works for multiple documents", {
  r <- default_tokenize(c("    this is a test.", "this is another       test."))
  expect_equal(r, c("this", "is", "a", "test", "this", "is", "another", "test"))
})
