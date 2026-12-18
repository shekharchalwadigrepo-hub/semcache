test_that("exact key is stable", {
  k1 <- make_exact_key("hello", "sys", "gpt-4")
  k2 <- make_exact_key("hello", "sys", "gpt-4")
  k3 <- make_exact_key("hello", "sys", "gpt-4o")
  expect_equal(k1, k2)
  expect_false(k1 == k3)
})

test_that("cosine similarity works", {
  a <- c(1, 0, 0)
  b <- c(1, 0, 0)
  c <- c(0, 1, 0)
  expect_equal(cosine_similarity(a, b), 1)
  expect_equal(cosine_similarity(a, c), 0)
})

test_that("init and basic set/get with exact match", {
  tmp <- tempfile()
  dir.create(tmp)
  semcache_init(cache_dir = tmp, embedding_fn = NULL, threshold = 0.9)

  semcache_set("What is R?", "R is a language", model = "test")
  res <- semcache_get("What is R?", model = "test")
  expect_equal(res$match_type, "exact")
  expect_equal(res$response, "R is a language")

  # Different prompt should miss without embeddings
  res2 <- semcache_get("Tell me about R", model = "test")
  expect_null(res2)

  unlink(tmp, recursive = TRUE)
})
