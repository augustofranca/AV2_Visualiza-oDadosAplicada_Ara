mod_panorama_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(
      class = "cabecalho-aba",
      h2("Degustação às cegas:"),
      uiOutput(ns("intro"))
    ),
    fluidRow(
      callout(
        title = "Os filtros valem para todas as abas",
        status = "warning",
        width = 12,
        elevation = 1,
        "O ícone à direita do topo abre o recorte por idade, gênero e expertise. A escolha de um favorito geral veio depois das notas de 1 a 5."
      )
    ),
    uiOutput(ns("kpis")),
    fluidRow(
      caixa_grafico(ns("idade"), "360px"),
      caixa_grafico(ns("xicaras"), "360px")
    ),
    fluidRow(
      caixa_grafico(ns("expertise"), "400px"),
      caixa_grafico(ns("estilo"), "400px")
    )
  )
}

mod_panorama_server <- function(id, dados) {
  moduleServer(id, function(input, output, session) {
    output$intro <- renderUI({
      p(
        paste0(
          fmt_n(nrow(dados())),
          " pessoas provaram quatro cafés distintos em uma grande degustação organizada por James Hoffmann e a Cometeer, na Great American Coffee Taste Test, realizada em outubro de 2023. O que os dados nos dizem sobre esse evento?"
        )
      )
    })

    output$kpis <- renderUI({
      d <- dados()
      n_fav <- sum(!is.na(d$favorito))
      lid <- lider_geral(d)
      n_adicao <- sum(!is.na(d$adicoes))
      pct_preto <- if (n_adicao) sum(d$adicoes == "Só preto", na.rm = TRUE) / n_adicao else NA_real_
      cor_lider <- if (is.na(lid$pct)) "primary" else unname(status_cafes[[lid$nome]])

      fluidRow(
        valueBox(
          value = fmt_n(nrow(d)),
          subtitle = "Respostas no recorte",
          icon = icon("mug-hot"),
          color = "primary",
          width = 3
        ),
        valueBox(
          value = fmt_n(n_fav),
          subtitle = "Escolheram um favorito geral",
          icon = icon("check"),
          color = "success",
          width = 3
        ),
        valueBox(
          value = lid$nome,
          subtitle = if (is.na(lid$pct)) "Sem favorito neste recorte" else paste0(fmt_pct(lid$pct), " das escolhas finais"),
          icon = icon("trophy"),
          color = cor_lider,
          width = 3
        ),
        valueBox(
          value = if (is.na(pct_preto)) "—" else fmt_pct(pct_preto),
          subtitle = "Bebe o café só preto",
          icon = icon("fill-drip"),
          color = "info",
          width = 3
        )
      )
    })

    output$idade <- renderPlot({
      grafico_barras(
        dados(), "idade", "Faixa etária",
        ordem = niveis_idade
      )
    }, res = 120, bg = "transparent")

    output$xicaras <- renderPlot({
      grafico_barras(
        dados(), "xicaras", "Xícaras por dia",
        ordem = niveis_xicaras
      )
    }, res = 120, bg = "transparent")

    output$expertise <- renderPlot({
      d <- dados() %>% mutate(expertise_txt = as.character(expertise))
      grafico_barras(
        d, "expertise_txt", "Expertise declarada, de 1 a 10",
        ordem = as.character(1:10)
      )
    }, res = 120, bg = "transparent")

    output$estilo <- renderPlot({
      grafico_barras(dados(), "estilo", "Estilo de que já gostavam antes da prova")
    }, res = 120, bg = "transparent")
  })
}
