#' @importFrom rlang %||%

# semcache package
# Persistent semantic (and hybrid) cache for ellmer / shinychat

.semcache_env <- new.env(parent = emptyenv())
.semcache_env$con <- NULL
.semcache_env$embedding_fn <- NULL
.semcache_env$threshold <- 0.85
.semcache_env$cache_dir <- NULL
.semcache_env$default_namespace <- "default"
.semcache_env$backend <- "sqlite"
.semcache_env$embedding_dim <- NULL

#' Initialize the semantic cache
#'
#' Creates or connects to a database that stores prompts, responses,
#' and their embeddings. Supports SQLite (default) or DuckDB with optional
#' vector similarity search (VSS extension) for larger caches.
#'
#' @param cache_dir Directory for the database file. Defaults to user cache dir.
#' @param embedding_fn Function that takes a character vector of texts and
#'   returns a matrix of embeddings (rows = texts). If NULL, only exact matching works.
#' @param threshold Default cosine similarity threshold (0-1). Higher = stricter.
#' @param default_namespace Default namespace for cache entries.
#' @param default_ttl_days Optional default time-to-live in days. NULL means never expire.
#' @param backend Character: `"sqlite"` (default) or `"duckdb"`. DuckDB enables
#'   faster vector search via the VSS extension when available.
#' @param ... Passed to `DBI::dbConnect`.
#' @return Invisible `TRUE`.
#' @export
semcache_init <- function(
    cache_dir = NULL,
    embedding_fn = NULL,
    threshold = 0.85,
    default_namespace = "default",
    default_ttl_days = NULL,
    backend = c("sqlite", "duckdb"),
    ...
) {
  backend <- match.arg(backend)
  if (is.null(cache_dir)) {
    cache_dir <- tools::R_user_dir("semcache", which = "cache")
  }
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)

  if (backend == "sqlite") {
    db_path <- file.path(cache_dir, "semcache.sqlite")
    con <- DBI::dbConnect(RSQLite::SQLite(), db_path, ...)
    DBI::dbExecute(con, "
      CREATE TABLE IF NOT EXISTS cache (
        id INTEGER PRIMARY KEY AUTOINCREMENT,
        namespace TEXT NOT NULL DEFAULT 'default',
        exact_key TEXT,
        prompt TEXT NOT NULL,
        response TEXT NOT NULL,
        embedding TEXT,
        system_prompt TEXT,
        model TEXT,
        provider TEXT,
        metadata TEXT,
        hit_count INTEGER DEFAULT 0,
        tokens_in INTEGER,
        tokens_out INTEGER,
        cost_estimate REAL,
        created_at TEXT DEFAULT CURRENT_TIMESTAMP,
        last_hit_at TEXT,
        expires_at TEXT
      )
    ")
    DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_exact ON cache(namespace, exact_key)")
    DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_expires ON cache(expires_at)")
  } else {
    if (!requireNamespace("duckdb", quietly = TRUE)) {
      stop("Install the 'duckdb' package to use the DuckDB backend.")
    }
    db_path <- file.path(cache_dir, "semcache.duckdb")
    con <- DBI::dbConnect(duckdb::duckdb(), db_path, ...)
    # Attempt to enable experimental VSS
    try({
      DBI::dbExecute(con, "INSTALL vss;")
      DBI::dbExecute(con, "LOAD vss;")
      DBI::dbExecute(con, "SET hnsw_enable_experimental_persistence = true;")
    }, silent = TRUE)
    DBI::dbExecute(con, "
      CREATE TABLE IF NOT EXISTS cache (
        id INTEGER PRIMARY KEY,
        namespace VARCHAR DEFAULT 'default',
        exact_key VARCHAR,
        prompt VARCHAR NOT NULL,
        response VARCHAR NOT NULL,
        embedding FLOAT[],
        system_prompt VARCHAR,
        model VARCHAR,
        provider VARCHAR,
        metadata VARCHAR,
        hit_count INTEGER DEFAULT 0,
        tokens_in INTEGER,
        tokens_out INTEGER,
        cost_estimate DOUBLE,
        created_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP,
        last_hit_at TIMESTAMP,
        expires_at TIMESTAMP
      )
    ")
  }

  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_namespace ON cache(namespace)")

  .semcache_env$con <- con
  .semcache_env$embedding_fn <- embedding_fn
  .semcache_env$threshold <- threshold
  .semcache_env$cache_dir <- cache_dir
  .semcache_env$default_namespace <- default_namespace
  .semcache_env$default_ttl_days <- default_ttl_days
  .semcache_env$backend <- backend

  semcache_purge_expired(con = con)

  cli::cli_alert_success("semcache ({backend}) initialized at {.path {db_path}}")
  invisible(TRUE)
}

.get_con <- function() {
  if (is.null(.semcache_env$con) || !DBI::dbIsValid(.semcache_env$con)) {
    semcache_init()
  }
  .semcache_env$con
}

#' Generate an exact cache key (SHA-256)
#'
#' @param prompt Character prompt.
#' @param system_prompt Optional system prompt.
#' @param model Optional model name.
#' @param history Optional character vector of previous messages (for history-aware keys).
#' @export
make_exact_key <- function(prompt, system_prompt = NULL, model = NULL, history = NULL) {
  hist_str <- if (!is.null(history) && length(history) > 0) paste(history, collapse = "\n") else ""
  key_parts <- c(prompt, system_prompt %||% "", model %||% "", hist_str)
  digest::digest(key_parts, algo = "sha256")
}

#' Cosine similarity between two vectors
#'
#' @param a Numeric vector.
#' @param b Numeric vector.
#' @return Numeric similarity.
#' @export
cosine_similarity <- function(a, b) {
  a <- as.numeric(a)
  b <- as.numeric(b)
  denom <- sqrt(sum(a^2)) * sqrt(sum(b^2))
  if (denom == 0) return(0)
  sum(a * b) / denom
}

#' Vectorized cosine similarities between one query vector and a matrix of embeddings
#' @keywords internal
.cosine_matrix <- function(query, mat) {
  # mat: rows = embeddings
  qnorm <- sqrt(sum(query^2))
  if (qnorm == 0) return(rep(0, nrow(mat)))
  norms <- sqrt(rowSums(mat^2))
  norms[norms == 0] <- 1
  as.numeric((mat %*% query) / (norms * qnorm))
}

.embed <- function(texts) {
  fn <- .semcache_env$embedding_fn
  if (is.null(fn)) return(NULL)
  embeddings <- fn(texts)
  if (is.vector(embeddings) && length(texts) == 1) {
    embeddings <- matrix(embeddings, nrow = 1)
  }
  embeddings
}

#' Store a prompt-response pair
#'
#' @param prompt Character prompt.
#' @param response Character response.
#' @param embedding Optional embedding vector or matrix.
#' @param system_prompt Optional system prompt.
#' @param model Optional model name.
#' @param provider Optional provider name.
#' @param metadata Optional list of metadata.
#' @param namespace Optional namespace.
#' @param ttl_days Optional TTL in days.
#' @param tokens_in Optional input token count.
#' @param tokens_out Optional output token count.
#' @param cost_estimate Optional cost estimate.
#' @param con Optional DBI connection.
#' @return Invisible TRUE.
#' @export
semcache_set <- function(
    prompt,
    response,
    embedding = NULL,
    system_prompt = NULL,
    model = NULL,
    provider = NULL,
    metadata = NULL,
    namespace = NULL,
    ttl_days = NULL,
    tokens_in = NULL,
    tokens_out = NULL,
    cost_estimate = NULL,
    con = NULL
) {
  con <- con %||% .get_con()
  namespace <- namespace %||% .semcache_env$default_namespace
  ttl_days <- ttl_days %||% .semcache_env$default_ttl_days

  exact_key <- make_exact_key(prompt, system_prompt, model, history = metadata$history)

  if (is.null(embedding) && !is.null(.semcache_env$embedding_fn)) {
    embedding <- .embed(prompt)
  }

  # Store embedding appropriately for backend
  if (.semcache_env$backend == "duckdb" && !is.null(embedding)) {
    emb_val <- as.numeric(embedding)
    if (is.null(.semcache_env$embedding_dim)) {
      .semcache_env$embedding_dim <- length(emb_val)
    }
    # For DuckDB we pass the vector; DBI handles FLOAT[]
    emb_to_store <- emb_val
  } else {
    emb_to_store <- if (!is.null(embedding)) jsonlite::toJSON(as.numeric(embedding), auto_unbox = FALSE) else NULL
  }

  meta_json <- if (!is.null(metadata)) jsonlite::toJSON(metadata, auto_unbox = TRUE) else NULL

  expires_at <- if (!is.null(ttl_days)) {
    format(Sys.time() + as.difftime(ttl_days, units = "days"), "%Y-%m-%d %H:%M:%S")
  } else NULL

  # Auto-estimate cost if not supplied
  if (is.null(cost_estimate) && !is.null(model)) {
    tin <- tokens_in %||% estimate_tokens(prompt)
    tout <- tokens_out %||% estimate_tokens(response)
    cost_estimate <- estimate_cost(model, tin, tout)
    tokens_in <- tin
    tokens_out <- tout
  }

  DBI::dbExecute(
    con,
    "INSERT INTO cache (
       namespace, exact_key, prompt, response, embedding,
       system_prompt, model, provider, metadata,
       tokens_in, tokens_out, cost_estimate, expires_at
     ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
    params = list(
      namespace, exact_key, prompt, response, emb_to_store,
      system_prompt, model, provider, meta_json,
      tokens_in, tokens_out, cost_estimate, expires_at
    )
  )
  # Try to build HNSW index once dimension is known (DuckDB only)
  if (.semcache_env$backend == "duckdb" && is.null(.semcache_env$hnsw_created) && !is.null(embedding)) {
    .semcache_env$hnsw_created <- TRUE
    try(semcache_create_hnsw_index(), silent = TRUE)
  }
  invisible(TRUE)
}

#' Retrieve cached response (hybrid exact then semantic)
#'
#' @param prompt Character prompt.
#' @param threshold Similarity threshold.
#' @param namespace Namespace to search.
#' @param system_prompt Optional system prompt (used for exact key).
#' @param model Optional model name (used for exact key).
#' @param history Optional conversation history.
#' @param con Optional connection.
#' @return List or NULL.
#' @export
semcache_get <- function(
    prompt,
    threshold = NULL,
    namespace = NULL,
    system_prompt = NULL,
    model = NULL,
    history = NULL,
    con = NULL
) {
  con <- con %||% .get_con()
  namespace <- namespace %||% .semcache_env$default_namespace
  threshold <- threshold %||% .semcache_env$threshold

  semcache_purge_expired(namespace = namespace, con = con)

  exact_key <- make_exact_key(prompt, system_prompt, model, history)

  # 1. Exact match
  exact <- DBI::dbGetQuery(
    con,
    "SELECT id, response, hit_count FROM cache
     WHERE namespace = ? AND exact_key = ? AND (expires_at IS NULL OR expires_at > CURRENT_TIMESTAMP)
     LIMIT 1",
    params = list(namespace, exact_key)
  )

  if (nrow(exact) > 0) {
    DBI::dbExecute(
      con,
      "UPDATE cache SET hit_count = hit_count + 1, last_hit_at = CURRENT_TIMESTAMP WHERE id = ?",
      params = list(exact$id[1])
    )
    return(list(
      response = exact$response[1],
      match_type = "exact",
      similarity = 1,
      matched_prompt = prompt,
      hit_count = exact$hit_count[1] + 1
    ))
  }

  # 2. Semantic match
  if (is.null(.semcache_env$embedding_fn)) return(NULL)

  query_emb <- .embed(prompt)
  if (is.null(query_emb)) return(NULL)
  if (is.matrix(query_emb)) query_emb <- query_emb[1, ]

  if (.semcache_env$backend == "duckdb") {
    # Prefer native DuckDB vector search when VSS is loaded
    q_str <- paste0("[", paste(query_emb, collapse = ","), "]")
    sql <- glue::glue("
      SELECT id, prompt, response, hit_count,
             array_cosine_similarity(embedding, {q_str}::FLOAT[]) AS sim
      FROM cache
      WHERE namespace = '{namespace}'
        AND embedding IS NOT NULL
        AND (expires_at IS NULL OR expires_at > CURRENT_TIMESTAMP)
      ORDER BY sim DESC
      LIMIT 1
    ")
    best <- tryCatch(DBI::dbGetQuery(con, sql), error = function(e) NULL)
    if (!is.null(best) && nrow(best) > 0 && best$sim[1] >= threshold) {
      DBI::dbExecute(con, "UPDATE cache SET hit_count = hit_count + 1, last_hit_at = CURRENT_TIMESTAMP WHERE id = ?",
                     params = list(best$id[1]))
      return(list(
        response = best$response[1],
        match_type = "semantic",
        similarity = best$sim[1],
        matched_prompt = best$prompt[1],
        hit_count = best$hit_count[1] + 1
      ))
    }
    return(NULL)
  }

  # Fallback pure-R search (SQLite or DuckDB without VSS)
  rows <- DBI::dbGetQuery(
    con,
    "SELECT id, prompt, response, embedding, hit_count FROM cache
     WHERE namespace = ? AND embedding IS NOT NULL
       AND (expires_at IS NULL OR expires_at > CURRENT_TIMESTAMP)",
    params = list(namespace)
  )
  if (nrow(rows) == 0) return(NULL)

  emb_list <- lapply(rows$embedding, function(e) {
    if (is.character(e)) jsonlite::fromJSON(e) else as.numeric(e)
  })
  emb_mat <- do.call(rbind, emb_list)
  sims <- .cosine_matrix(query_emb, emb_mat)

  best_idx <- which.max(sims)
  best_sim <- sims[best_idx]

  if (best_sim >= threshold) {
    DBI::dbExecute(
      con,
      "UPDATE cache SET hit_count = hit_count + 1, last_hit_at = CURRENT_TIMESTAMP WHERE id = ?",
      params = list(rows$id[best_idx])
    )
    return(list(
      response = rows$response[best_idx],
      match_type = "semantic",
      similarity = best_sim,
      matched_prompt = rows$prompt[best_idx],
      hit_count = rows$hit_count[best_idx] + 1
    ))
  }
  NULL
}

#' Generic semantic cache wrapper
#'
#' Works with ellmer Chat objects, plain functions, or objects that have a
#' `$chat()` / `$complete()` method. Designed so users of tidyllm, chatLLM,
#' llm.api, clinChat, and similar packages can add caching with minimal changes.
#'
#' @param x An ellmer Chat object, a function that accepts a prompt, or an
#'   object with a `$chat()` or `$complete()` method.
#' @param prompt Character prompt.
#' @param ... Additional arguments passed to the underlying call.
#' @param threshold Similarity threshold.
#' @param namespace Cache namespace.
#' @param ttl_days Optional TTL.
#' @param history Optional conversation history for exact-key generation.
#' @param model Optional model name (used for cost tracking and exact key).
#' @param system_prompt Optional system prompt (used for exact key).
#' @return The response (character).
#' @export
semcached <- function(
    x,
    prompt,
    ...,
    threshold = NULL,
    namespace = NULL,
    ttl_days = NULL,
    history = NULL,
    model = NULL,
    system_prompt = NULL
) {
  # Extract metadata when possible
  provider <- NULL
  if (is.object(x) && !is.null(tryCatch(x$get_model, error = function(e) NULL))) {
    model <- model %||% tryCatch(x$get_model(), error = function(e) NULL)
    system_prompt <- system_prompt %||% tryCatch(x$get_system_prompt(), error = function(e) NULL)
    provider <- tryCatch(x$get_provider(), error = function(e) NULL)
  }

  cached <- semcache_get(
    prompt,
    threshold = threshold,
    namespace = namespace,
    system_prompt = system_prompt,
    model = model,
    history = history
  )

  if (!is.null(cached)) {
    type <- if (cached$match_type == "exact") "exact" else paste0("semantic (", round(cached$similarity, 3), ")")
    cli::cli_alert_info("semcache HIT ({type})")
    return(cached$response)
  }

  cli::cli_alert_info("semcache MISS - calling model")

  # Dispatch
  response <- if (is.object(x) && is.function(tryCatch(x$chat, error = function(e) NULL))) {
    x$chat(prompt, ...)
  } else if (is.function(x)) {
    x(prompt, ...)
  } else if (is.object(x) && is.function(tryCatch(x$complete, error = function(e) NULL))) {
    x$complete(prompt, ...)
  } else if (is.object(x) && is.function(tryCatch(x$generate, error = function(e) NULL))) {
    x$generate(prompt, ...)
  } else {
    stop("Unsupported object. Pass an ellmer Chat, a function, or an object with $chat() / $complete().")
  }

  meta <- if (!is.null(history)) list(history = history) else NULL

  semcache_set(
    prompt = prompt,
    response = as.character(response),
    system_prompt = system_prompt,
    model = model,
    provider = provider,
    namespace = namespace,
    ttl_days = ttl_days,
    metadata = meta
  )

  response
}

#' Semantic / hybrid cached chat with an ellmer Chat object
#'
#' Thin wrapper around `semcached()` for ellmer objects.
#' Prefer `semcached()` for new code.
#'
#' @inheritParams semcached
#' @param chat An ellmer Chat object.
#' @export
semcached_chat <- function(chat, prompt, threshold = NULL, namespace = NULL, ttl_days = NULL, history = NULL, ...) {
  semcached(
    chat,
    prompt,
    ...,
    threshold = threshold,
    namespace = namespace,
    ttl_days = ttl_days,
    history = history
  )
}

#' Convenience wrapper for shinychat
#'
#' @param chat An ellmer Chat object.
#' @param user_input User message.
#' @param chat_id shinychat UI id.
#' @param threshold Similarity threshold.
#' @param namespace Cache namespace.
#' @return Invisible response.
#' @export
semcached_shinychat_respond <- function(chat, user_input, chat_id = "chat", threshold = NULL, namespace = NULL) {
  if (!requireNamespace("shinychat", quietly = TRUE)) {
    stop("Package 'shinychat' is required.")
  }
  response <- semcached_chat(chat, user_input, threshold = threshold, namespace = namespace)
  shinychat::chat_append(chat_id, response)
  invisible(response)
}

#' List recent cache entries
#'
#' @param limit Maximum number of rows.
#' @param namespace Namespace to list.
#' @param con Optional connection.
#' @return Data frame.
#' @export
semcache_list <- function(limit = 20, namespace = NULL, con = NULL) {
  con <- con %||% .get_con()
  ns <- namespace %||% .semcache_env$default_namespace
  DBI::dbGetQuery(
    con,
    "SELECT id, namespace, prompt, substr(response, 1, 60) AS response_preview,
            hit_count, created_at, last_hit_at, expires_at,
            CASE WHEN embedding IS NOT NULL THEN 1 ELSE 0 END AS has_embedding
     FROM cache
     WHERE namespace = ?
     ORDER BY created_at DESC LIMIT ?",
    params = list(ns, limit)
  )
}

#' Clear the cache (optionally for one namespace)
#'
#' @param confirm If TRUE and interactive, ask for confirmation.
#' @param namespace Optional namespace to clear.
#' @param con Optional connection.
#' @return Invisible logical.
#' @export
semcache_clear <- function(confirm = TRUE, namespace = NULL, con = NULL) {
  if (confirm && interactive()) {
    msg <- if (is.null(namespace)) "Clear entire semantic cache?" else paste0("Clear namespace '", namespace, "'?")
    ans <- readline(paste0(msg, " (y/N) "))
    if (!tolower(substr(ans, 1, 1)) == "y") return(invisible(FALSE))
  }
  con <- con %||% .get_con()
  if (is.null(namespace)) {
    DBI::dbExecute(con, "DELETE FROM cache")
    cli::cli_alert_success("Entire semantic cache cleared.")
  } else {
    DBI::dbExecute(con, "DELETE FROM cache WHERE namespace = ?", params = list(namespace))
    cli::cli_alert_success("Namespace {.val {namespace}} cleared.")
  }
  invisible(TRUE)
}

#' Purge expired entries
#'
#' @param namespace Optional namespace.
#' @param con Optional connection.
#' @return Number of rows deleted.
#' @export
semcache_purge_expired <- function(namespace = NULL, con = NULL) {
  con <- con %||% .get_con()
  if (is.null(namespace)) {
    n <- DBI::dbExecute(con, "DELETE FROM cache WHERE expires_at IS NOT NULL AND expires_at <= CURRENT_TIMESTAMP")
  } else {
    n <- DBI::dbExecute(
      con,
      "DELETE FROM cache WHERE namespace = ? AND expires_at IS NOT NULL AND expires_at <= CURRENT_TIMESTAMP",
      params = list(namespace)
    )
  }
  if (n > 0) cli::cli_alert_info("Purged {n} expired entr{?y/ies}.")
  invisible(n)
}

#' Get simple cost / savings summary
#'
#' @param namespace Namespace to summarise.
#' @param con Optional connection.
#' @return Data frame with stats.
#' @export
semcache_stats <- function(namespace = NULL, con = NULL) {
  con <- con %||% .get_con()
  ns <- namespace %||% .semcache_env$default_namespace
  stats <- DBI::dbGetQuery(
    con,
    "SELECT
       COUNT(*) AS total_entries,
       SUM(hit_count) AS total_hits,
       SUM(COALESCE(cost_estimate, 0)) AS estimated_cost_stored,
       SUM(hit_count * COALESCE(cost_estimate, 0)) AS estimated_savings
     FROM cache WHERE namespace = ?",
    params = list(ns)
  )
  stats
}

# Embedding helpers -----------------------------------------------------------

#' Embed texts with OpenAI
#'
#' @param texts Character vector of texts.
#' @param model OpenAI embedding model.
#' @param api_key API key.
#' @return Matrix of embeddings.
#' @export
embed_openai <- function(texts, model = "text-embedding-3-small", api_key = Sys.getenv("OPENAI_API_KEY")) {
  if (!requireNamespace("httr2", quietly = TRUE)) stop("Install 'httr2' to use embed_openai().")
  if (!nzchar(api_key)) stop("OPENAI_API_KEY not set.")

  resp <- httr2::request("https://api.openai.com/v1/embeddings") |>
    httr2::req_headers(Authorization = paste("Bearer", api_key)) |>
    httr2::req_body_json(list(input = texts, model = model)) |>
    httr2::req_perform()

  data <- httr2::resp_body_json(resp)
  do.call(rbind, lapply(data$data, function(x) x$embedding))
}

#' Embed texts with a local Ollama model
#'
#' @param texts Character vector of texts.
#' @param model Ollama model name.
#' @param host Ollama server URL.
#' @return Matrix of embeddings.
#' @export
embed_ollama <- function(texts, model = "nomic-embed-text", host = "http://localhost:11434") {
  if (!requireNamespace("httr2", quietly = TRUE)) stop("Install 'httr2' to use embed_ollama().")
  embs <- lapply(texts, function(t) {
    resp <- httr2::request(paste0(host, "/api/embeddings")) |>
      httr2::req_body_json(list(model = model, prompt = t)) |>
      httr2::req_perform()
    httr2::resp_body_json(resp)$embedding
  })
  do.call(rbind, embs)
}

# Token / cost estimation helpers ---------------------------------------------

#' Rough token estimate
#'
#' Provides two simple options:
#' - `"chars"` (default): ~4 characters per token
#' - `"words"`: approximate 0.75 tokens per word (common English heuristic)
#'
#' For production accuracy use a proper tokenizer (e.g. via the `tiktoken` or `tokenizers` package)
#' and pass the result yourself to `semcache_set()`.
#'
#' @param text Character string or vector.
#' @param method `"chars"` or `"words"`.
#' @return Integer token count(s).
#' @export
estimate_tokens <- function(text, method = c("chars", "words")) {
  method <- match.arg(method)
  if (method == "chars") {
    as.integer(ceiling(nchar(text) / 4))
  } else {
    # simple word-based approximation
    words <- lengths(strsplit(text, "\\s+"))
    as.integer(ceiling(words * 0.75))
  }
}

#' Estimate cost in USD for a prompt/response pair
#'
#' Approximate pricing (updated for 2026). Includes more models.
#' Update the internal table or override by supplying `cost_estimate` directly.
#'
#' @param model Model name (matched loosely).
#' @param tokens_in Input tokens.
#' @param tokens_out Output tokens.
#' @return Numeric cost in USD.
#' @export
estimate_cost <- function(model, tokens_in, tokens_out) {
  model <- tolower(model %||% "")
  # Rough per-1M token prices (input, output) - approximate 2026 figures
  prices <- list(
    "gpt-4o" = c(2.50, 10.00),
    "gpt-4o-mini" = c(0.15, 0.60),
    "gpt-4.1" = c(2.00, 8.00),
    "gpt-4.1-mini" = c(0.40, 1.60),
    "gpt-4.1-nano" = c(0.10, 0.40),
    "o1" = c(15.00, 60.00),
    "o1-mini" = c(3.00, 12.00),
    "claude-3-5-sonnet" = c(3.00, 15.00),
    "claude-3-5-haiku" = c(0.80, 4.00),
    "claude-3-opus" = c(15.00, 75.00),
    "gemini-1.5-pro" = c(1.25, 5.00),
    "gemini-1.5-flash" = c(0.075, 0.30),
    "gemini-2.0-flash" = c(0.10, 0.40),
    "grok-2" = c(2.00, 10.00),
    "grok-3" = c(3.00, 15.00),
    "llama3" = c(0.00, 0.00),          # local / free
    "default" = c(1.00, 3.00)
  )
  key <- if (grepl("gpt-4o-mini|gpt-4\\.1-mini|gpt-4\\.1-nano", model)) "gpt-4o-mini"
         else if (grepl("gpt-4o|gpt-4\\.1", model)) "gpt-4o"
         else if (grepl("o1-mini", model)) "o1-mini"
         else if (grepl("o1", model)) "o1"
         else if (grepl("claude.*opus", model)) "claude-3-opus"
         else if (grepl("claude.*sonnet", model)) "claude-3-5-sonnet"
         else if (grepl("claude.*haiku", model)) "claude-3-5-haiku"
         else if (grepl("gemini.*flash|gemini-2", model)) "gemini-2.0-flash"
         else if (grepl("gemini.*pro", model)) "gemini-1.5-pro"
         else if (grepl("grok-3", model)) "grok-3"
         else if (grepl("grok", model)) "grok-2"
         else if (grepl("llama|ollama|local", model)) "llama3"
         else "default"
  p <- prices[[key]]
  (tokens_in * p[1] + tokens_out * p[2]) / 1e6
}

#' Create or recreate HNSW index on DuckDB backend
#'
#' Call after the first embeddings are stored so the dimension is known.
#' Requires the VSS extension to be loaded.
#'
#' @param dim Embedding dimension (detected automatically if NULL).
#' @param metric Distance metric: "cosine", "l2sq", or "inner_product".
#' @export
semcache_create_hnsw_index <- function(dim = NULL, metric = "cosine") {
  if (.semcache_env$backend != "duckdb") {
    cli::cli_alert_warning("HNSW index is only available with the DuckDB backend.")
    return(invisible(FALSE))
  }
  con <- .get_con()
  dim <- dim %||% .semcache_env$embedding_dim
  if (is.null(dim)) {
    # Try to detect from existing data
    res <- tryCatch(
      DBI::dbGetQuery(con, "SELECT embedding FROM cache WHERE embedding IS NOT NULL LIMIT 1"),
      error = function(e) NULL
    )
    if (!is.null(res) && nrow(res) > 0) {
      dim <- length(res$embedding[[1]])
      .semcache_env$embedding_dim <- dim
    }
  }
  if (is.null(dim)) {
    cli::cli_alert_warning("Cannot determine embedding dimension yet. Store at least one entry first.")
    return(invisible(FALSE))
  }
  # Drop old index if exists and recreate with fixed dimension
  try(DBI::dbExecute(con, "DROP INDEX IF EXISTS idx_hnsw_embedding"), silent = TRUE)
  sql <- glue::glue("
    CREATE INDEX idx_hnsw_embedding ON cache USING HNSW (embedding)
    WITH (metric = '{metric}')
  ")
  tryCatch({
    DBI::dbExecute(con, sql)
    cli::cli_alert_success("HNSW index created (dim = {dim}, metric = {metric})")
    invisible(TRUE)
  }, error = function(e) {
    cli::cli_alert_warning("Could not create HNSW index: {e$message}")
    invisible(FALSE)
  })
}

