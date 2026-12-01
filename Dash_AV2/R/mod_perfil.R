mod_perfil_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(
      class = "cabecalho-aba",
      h2("Quem sentou para provar"),
      p("Idade, estudo, trabalho e se o favorito geral muda de um grupo para outro.")
    ),
    fluidRow(
      callout(
        title = "Este público não representa os Estados Unidos",
        status = "info",
        width = 12,
        elevation = 1,
        "Respondeu quem pediu o kit e preencheu o formulário. O grupo é mais jovem, mais branco e mais diplomado do que o país. Dá para ler a prova. Não dá para estender o resultado aos americanos em geral."
      )
    ),
    fluidRow(
      caixa_grafico(ns("genero"), "320px"),
      caixa_grafico(ns("escolaridade"), "340px")
    ),
    fluidRow(
      caixa_grafico(ns("ocupacao"), "340px"),
      caixa_grafico(ns("trabalho"), "280px")
    ),
    fluidRow(
      caixa_grafico(ns("por_idade"), "380px", 12)
    ),
    fluidRow(
      caixa_grafico(ns("por_expertise"), "440px", 12)
    ),
    fluidRow(
      caixa_grafico(ns("etnia"), "340px"),
      caixa_grafico(ns("afiliacao"), "300px")
    )
  )
}

mod_perfil_server <- function(id, dados) {
  moduleServer(id, function(input, output, session) {
    output$genero <- renderPlot({
      grafico_barras(dados(), "genero", "Gênero", ordem = niveis_genero)
    }, res = 120, bg = "transparent")

    output$escolaridade <- renderPlot({
      grafico_barras(
        dados(), "escolaridade", "Escolaridade",
        ordem = niveis_escolaridade
      )
    }, res = 120, bg = "transparent")

    output$ocupacao <- renderPlot({
      grafico_barras(dados(), "ocupacao", "Ocupação", ordem = niveis_ocupacao)
    }, res = 120, bg = "transparent")

    output$trabalho <- renderPlot({
      grafico_barras(dados(), "trabalho", "Onde trabalha", ordem = niveis_trabalho)
    }, res = 120, bg = "transparent")

    output$por_idade <- renderPlot({
      grafico_favorito_por(
        dados(), "idade", "Favorito geral por idade",
        ordem = niveis_idade
      )
    }, res = 120, bg = "transparent")

    output$por_expertise <- renderPlot({
      d <- dados() %>% mutate(expertise_txt = as.character(expertise))
      grafico_favorito_por(
        d, "expertise_txt", "Favorito geral por expertise declarada",
        ordem = as.character(1:10)
      )
    }, res = 120, bg = "transparent")

    output$etnia <- renderPlot({
      grafico_barras(dados(), "etnia", "Raça ou etnia declarada")
    }, res = 120, bg = "transparent")

    output$afiliacao <- renderPlot({
      grafico_barras(
        dados(), "afiliacao", "Filiação política declarada",
        ordem = niveis_afiliacao
      )
    }, res = 120, bg = "transparent")
  })
}
