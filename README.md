# semcache

**Persistent hybrid exact + semantic cache for `ellmer` and `shinychat`.**

Complements the exact-match `chatcache` package with semantic similarity lookup, namespaces, TTL, and cost tracking.

## Features

- **Hybrid lookup**: Exact match first, then semantic (cosine similarity)
- Optional **DuckDB backend** with VSS extension for larger caches
- Namespaces for isolating caches (users, studies, apps)
- Optional TTL / expiry
- History-aware exact keys
- Basic cost / savings tracking
- OpenAI and local Ollama embedding helpers
- Drop-in `semcached_chat()` and `semcached_shinychat_respond()`
- Pure R + SQLite (no heavy dependencies)

## Installation

```r
# From the provided source folder or archive
remotes::install_local("path/to/semcache")

# Or once published:
# remotes::install_github("shekharchalwadigrepo-hub/semcache")
```

Recommended packages:

```r
install.packages(c("ellmer", "shinychat", "httr2", "digest"))
```

## Quick Start

```r
library(semcache)
library(ellmer)

# Local embeddings (privacy-friendly)
# ollama pull nomic-embed-text
semcache_init(
  embedding_fn = function(texts) embed_ollama(texts, model = "nomic-embed-text"),
  threshold = 0.85,
  default_namespace = "default",
  default_ttl_days = 90
)

chat <- chat_openai(system_prompt = "Be concise.")

ans1 <- semcached_chat(chat, "What is the capital of France?")
ans2 <- semcached_chat(chat, "France capital?")   # semantic hit
```

## Generic interface

`semcached()` works with more than just ellmer:

```r
# ellmer / clinChat
ans <- semcached(chat, "Summarize the trial")

# Plain function
my_llm <- function(prompt) call_some_api(prompt)
ans <- semcached(my_llm, "What is R?")

# Objects with $chat() or $complete()
ans <- semcached(tidyllm_obj, "Explain the result")
```

This lets users of tidyllm, chatLLM, llm.api, clinChat, and custom wrappers
get semantic caching without rewriting their code.

| Function | Description |
|----------|-------------|
| `semcache_init()` | Initialize store |
| `semcached_chat()` | Cached ellmer call (hybrid) |
| `semcached_shinychat_respond()` | For shinychat UIs |
| `semcache_get()` / `semcache_set()` | Manual operations |
| `semcache_list()` | List entries |
| `semcache_clear()` | Clear (whole or namespace) |
| `semcache_purge_expired()` | Remove expired |
| `semcache_stats()` | Hits and estimated savings |
| `make_exact_key()` | SHA-256 key helper |
| `embed_openai()` / `embed_ollama()` | Embedding helpers |

## Notes

- Exact matching works even without an embedding function.
- Semantic matching requires an `embedding_fn`.
- Vector search is currently pure R (matrix cosine). Suitable for thousands of entries; a DuckDB or external vector backend can be added later.
- Embeddings stored as JSON for portability.

## Demo Shiny app

An offline demo is included:

```r
shiny::runApp(system.file("shiny-demo", package = "semcache"))
```

It uses a mock chat object so you can see exact-match caching without an API key.

- [chatcache](https://cran.r-project.org/package=chatcache) — exact-match cache
- [clinChat](https://cran.r-project.org/package=clinChat) — privacy-aware clinical interfaces

MIT License

**Author:** Shekhar Eranna Chalwadi  
**Email:** skrchalwadicg@gmail.com  
**GitHub:** [shekharchalwadigrepo-hub](https://github.com/shekharchalwadigrepo-hub)
