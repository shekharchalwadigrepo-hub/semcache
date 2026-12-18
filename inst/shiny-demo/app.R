# Small demo Shiny app for semcache
# Run with: shiny::runApp(system.file("demo", package = "semcache"))

library(shiny)
library(bslib)
library(shinychat)
library(semcache)

# Initialise a temporary in-memory-style cache for the demo
# (uses SQLite in a temp directory)
if (!exists(".demo_init")) {
  tmp_dir <- file.path(tempdir(), "semcache-demo")
  dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)
  semcache_init(
    cache_dir = tmp_dir,
    embedding_fn = NULL,          # exact-only for the demo (no external calls)
    threshold = 0.85,
    default_namespace = "demo",
    backend = "sqlite"
  )
  .demo_init <- TRUE
}

ui <- page_fillable(
  theme = bs_theme(bootswatch = "flatly"),
  title = "semcache Demo",
  layout_sidebar(
    sidebar = sidebar(
      title = "semcache Demo",
      width = 320,
      p("This demo uses an exact-match cache (no embeddings) so it runs offline."),
      p("Ask the same question twice to see a cache hit."),
      hr(),
      actionButton("clear", "Clear demo cache", class = "btn-warning"),
      actionButton("list", "Show cache list"),
      actionButton("stats", "Show stats"),
      hr(),
      verbatimTextOutput("info")
    ),
    chat_ui("chat", height = "100%")
  )
)

server <- function(input, output, session) {
  # Mock chat object that just echoes with a delay (no real LLM)
  mock_chat <- structure(
    list(
      chat = function(prompt, ...) {
        Sys.sleep(0.4)  # simulate latency
        paste0("Mock response to: ", prompt,
               "\n\n(This would normally come from an LLM. ",
               "On a cache hit the response is returned instantly.)")
      },
      get_model = function() "mock-model",
      get_provider = function() "demo",
      get_system_prompt = function() "You are a helpful assistant."
    ),
    class = "Chat"
  )

  observeEvent(input$chat_user_input, {
    # Use the cached path
    resp <- semcached_chat(
      mock_chat,
      input$chat_user_input,
      namespace = "demo"
    )
    chat_append("chat", resp)
  })

  observeEvent(input$clear, {
    semcache_clear(confirm = FALSE, namespace = "demo")
    output$info <- renderText("Cache cleared.")
  })

  observeEvent(input$list, {
    df <- semcache_list(namespace = "demo", limit = 10)
    output$info <- renderPrint(df)
  })

  observeEvent(input$stats, {
    s <- semcache_stats(namespace = "demo")
    output$info <- renderPrint(s)
  })
}

shinyApp(ui, server)
