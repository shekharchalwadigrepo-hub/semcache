# semcache 0.1.1

* CRAN incoming fixes: LICENSE stub format and spelling word list.

# semcache 0.1.0

* Initial release by Shekhar Eranna Chalwadi (skrchalwadicg@gmail.com).
* Persistent hybrid exact + semantic cache for ellmer and shinychat.
* Optional DuckDB backend with automatic HNSW index creation.
* Namespaces, TTL, history-aware exact keys.
* Token estimation options (`chars` / `words`) and expanded 2026 pricing table
  (GPT-4o, o1, Claude 3.5, Gemini, Grok, local models, etc.).
* Lightweight generic `semcached()` interface that works with ellmer, functions,
  and objects exposing `$chat()` / `$complete()` (tidyllm, chatLLM, llm.api, clinChat, etc.).
* Small offline demo Shiny app (`inst/shiny-demo/app.R`).
* Complete Rd man pages.
* Clinical-data example vignette.
* API style aligned with chatcache.
