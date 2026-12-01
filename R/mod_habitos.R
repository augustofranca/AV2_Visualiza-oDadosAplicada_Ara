mod_habitos_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(
      class = "cabecalho-aba",
      h2("Como esse público bebe café"),
      p("Fora da prova: a bebida do dia a dia, o preparo em casa, a torra de que gostam, o gasto e quantas xícaras cabem em cada escolaridade.")
    ),
    uiOutput(ns("kpis")),
    fluidRow(
      caixa_grafico(ns("bebida"), "440px"),
      caixa_grafico(ns("preparo"), "440px")
    ),
    fluidRow(
      caixa_grafico(ns("onde"), "320px"),
      caixa_grafico(ns("motivo"), "320px")
    ),
    fluidRow(
      caixa_grafico(ns("torra"), "340px"),
      caixa_grafico(ns("intensidade"), "340px")
    ),
    fluidRow(
      caixa_grafico(ns("gasto"), "340px"),
      caixa_grafico(ns("equipamento"), "360px")
    ),
    fluidRow(
      caixa_grafico(ns("xicaras_escola"), "460px", 12)
    )
  )
}

mod_habitos_server <- function(id, dados) {
  moduleServer(id, function(input, output, session) {
    output$kpis <- renderUI({
      d <- dados()
      sabor <- pct_sim(d$gosta_sabor)
      origem <- pct_sim(d$conhece_origem)
      equipamento <- pct_sim(d$vale_equipamento)
      fluidRow(
        valueBox(
          value = if (is.na(sabor)) "—" else fmt_pct(sabor),
          subtitle = "Gosta do sabor do café",
          icon = icon("heart"),
          color = "warning",
          width = 4
        ),
        valueBox(
          value = if (is.na(origem)) "—" else fmt_pct(origem),
          subtitle = "Sabe de onde vem o café",
          icon = icon("location-dot"),
          color = "success",
          width = 4
        ),
        valueBox(
          value = if (is.na(equipamento)) "—" else fmt_pct(equipamento),
          subtitle = "Acha que o equipamento valeu",
          icon = icon("blender"),
          color = "primary",
          width = 4
        )
      )
    })

    output$bebida <- renderPlot({
      grafico_barras(dados(), "bebida", "Bebida favorita no dia a dia")
    }, res = 120, bg = "transparent")

    output$preparo <- renderPlot({
      grafico_multi(dados(), "preparo", "Como prepara em casa")
    }, res = 120, bg = "transparent")

    output$onde <- renderPlot({
      grafico_multi(dados(), "onde", "Onde bebe")
    }, res = 120, bg = "transparent")

    output$motivo <- renderPlot({
      grafico_multi(dados(), "motivo", "Por que bebe café")
    }, res = 120, bg = "transparent")

    output$torra <- renderPlot({
      grafico_barras(dados(), "torra", "Torra de que gosta", ordem = niveis_torra)
    }, res = 120, bg = "transparent")

    output$intensidade <- renderPlot({
      grafico_barras(
        dados(), "intensidade", "Intensidade de que gosta",
        ordem = niveis_intensidade
      )
    }, res = 120, bg = "transparent")

    output$gasto <- renderPlot({
      grafico_barras(
        dados(), "gasto_mensal", "Gasto mensal com café",
        ordem = niveis_gasto
      )
    }, res = 120, bg = "transparent")

    output$equipamento <- renderPlot({
      grafico_barras(
        dados(), "gasto_equipamento", "Quanto já gastou em equipamento",
        ordem = niveis_equipamento
      )
    }, res = 120, bg = "transparent")

    output$xicaras_escola <- renderPlot({
      grafico_xicaras_escolaridade(dados())
    }, res = 110, bg = "transparent")
  })
}
