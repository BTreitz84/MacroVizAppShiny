here::i_am("app.R")

panel <- read_panel()
catalog <- read_catalog()

shinyApp(
  ui = app_ui(panel, catalog),
  server = app_server(panel, catalog)
)
