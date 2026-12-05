here::i_am("app.R")

panel <- read_panel()
catalog <- read_catalog()
build <- read_latest_build()

shinyApp(
  ui = app_ui(panel, catalog, build),
  server = app_server(panel, catalog),
  enableBookmarking = "url"
)
