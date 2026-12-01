mod_metodologia_ui <- function(id) {
  tagList(
    div(
      class = "cabecalho-aba",
      h2("Metodologia"),
      p("De onde vem a base e como este dashboard foi feito.")
    ),
    div(
      class = "secao-metodo",
      h3("A base de dados"),
      p(
        "A base é o coffee_survey da TidyTuesday de 14 de maio de 2024, a semana 20 daquele ano. A TidyTuesday é o projeto semanal de dados da comunidade tidyverse. O arquivo reúne as respostas da Great American Coffee Taste Test, realizada em outubro de 2023 por James Hoffmann e a Cometeer."
      ),
      p(
        "São 4.042 formulários. Cada pessoa provou quatro cafés às cegas, marcados só como A, B, C e D, e deu nota de amargor, acidez e preferência. Também respondeu sobre hábitos, gasto e perfil. Entrou quem pediu o kit e preencheu o formulário. Esse público não representa a população dos Estados Unidos."
      )
    ),
    div(
      class = "secao-metodo",
      h3("A construção"),
      p("O dashboard foi escrito em R. Os pacotes usados na construção foram estes:"),
      tags$ul(
        tags$li(HTML("<strong>shiny</strong>, a aplicação e a reação aos filtros.")),
        tags$li(HTML("<strong>bs4Dash</strong>, as abas, o menu, os cartões e o recorte abaixo das abas.")),
        tags$li(HTML("<strong>fresh</strong>, o tema, lido das cores definidas no CSS.")),
        tags$li(HTML("<strong>readr</strong>, a leitura do CSV.")),
        tags$li(HTML("<strong>dplyr</strong>, <strong>tidyr</strong>, <strong>stringr</strong> e <strong>forcats</strong>, o tratamento e a organização das respostas.")),
        tags$li(HTML("<strong>ggplot2</strong>, os gráficos."))
      ),
      p(
        "dplyr, tidyr, forcats, ggplot2, readr e stringr fazem parte do tidyverse. O dashboard foi construído com o auxílio de um agente de inteligência artificial."
      )
    )
  )
}
