mod_cafes_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(
      class = "cabecalho-aba",
      h2("Os quatro cafés"),
      p("Cada pessoa deu nota de amargor, acidez e preferência e, em seguida, escolheu entre A, B e C, entre A e D, e um favorito geral. Os cafés seguem às cegas, com os rótulos da prova.")
    ),
    div(
      class = "legenda-cafes",
      span(tags$i(class = "swatch swatch-a"), "Café A"),
      span(tags$i(class = "swatch swatch-b"), "Café B"),
      span(tags$i(class = "swatch swatch-c"), "Café C"),
      span(tags$i(class = "swatch swatch-d"), "Café D")
    ),
    uiOutput(ns("kpis")),
    fluidRow(
      caixa_grafico(ns("favorito"), "340px", 5),
      caixa_grafico(ns("medias"), "340px", 7)
    ),
    fluidRow(
      caixa_grafico(ns("likert"), "340px", 7),
      caixa_grafico(ns("confrontos"), "380px", 5)
    ),
    fluidRow(
      caixa_grafico(ns("por_idade"), "460px", 12)
    ),
    fluidRow(
      caixa_grafico(ns("dispersao"), "460px", 12)
    )
  )
}

mod_cafes_server <- function(id, dados) {
  moduleServer(id, function(input, output, session) {
    output$kpis <- renderUI({
      d <- dados() %>% filter(!is.na(favorito))
      tab <- d %>%
        count(favorito, .drop = FALSE) %>%
        complete(favorito = niveis_cafe, fill = list(n = 0))
      total <- sum(tab$n)
      caixas <- lapply(niveis_cafe, function(cafe) {
        n <- tab$n[tab$favorito == cafe]
        n <- if (length(n)) n[[1]] else 0L
        valueBox(
          value = if (total) fmt_pct(n / total) else "—",
          subtitle = paste0(cafe, " · ", fmt_n(n), " votos"),
          icon = icon("mug-hot"),
          color = unname(status_cafes[[cafe]]),
          width = 3
        )
      })
      do.call(fluidRow, caixas)
    })

    output$favorito <- renderPlot({
      grafico_barras(
        dados(), "favorito", "Favorito geral",
        ordem = niveis_cafe, colorir = TRUE
      )
    }, res = 120, bg = "transparent")

    output$medias <- renderPlot({
      grafico_medias(dados())
    }, res = 120, bg = "transparent")

    output$likert <- renderPlot({
      grafico_likert(dados())
    }, res = 120, bg = "transparent")

    output$confrontos <- renderPlot({
      grafico_confrontos(dados())
    }, res = 120, bg = "transparent")

    output$por_idade <- renderPlot({
      grafico_dispersao(dados(), "preferencia", "idade")
    }, res = 110, bg = "transparent")

    output$dispersao <- renderPlot({
      grafico_dispersao(dados(), "preferencia", "expertise")
    }, res = 110, bg = "transparent")
  })
}
