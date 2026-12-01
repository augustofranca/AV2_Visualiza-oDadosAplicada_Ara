server <- function(input, output, session) {
  dados_filtrados <- reactive({
    d <- dados
    if (is.null(input$filtro_expertise)) {
      return(d)
    }

    idades <- input$filtro_idade
    if (is.null(idades)) {
      d <- d[0, , drop = FALSE]
    } else if (length(idades) < length(niveis_idade)) {
      d <- dplyr::filter(d, .data$idade %in% idades)
    }

    generos <- input$filtro_genero
    if (is.null(generos)) {
      d <- d[0, , drop = FALSE]
    } else if (length(generos) < length(niveis_genero)) {
      d <- dplyr::filter(d, .data$genero %in% generos)
    }

    faixa <- input$filtro_expertise
    if (faixa[[1]] > 1 || faixa[[2]] < 10) {
      d <- dplyr::filter(
        d,
        !is.na(.data$expertise),
        .data$expertise >= faixa[[1]],
        .data$expertise <= faixa[[2]]
      )
    }
    d
  })

  output$recorte_n <- renderText({
    paste(fmt_n(nrow(dados_filtrados())), "respostas neste recorte")
  })

  observeEvent(input$filtro_limpar, {
    updateCheckboxGroupInput(session, "filtro_idade", selected = niveis_idade)
    updateCheckboxGroupInput(session, "filtro_genero", selected = niveis_genero)
    updateSliderInput(session, "filtro_expertise", value = c(1, 10))
  })

  mod_panorama_server("panorama", dados_filtrados)
  mod_cafes_server("cafes", dados_filtrados)
  mod_habitos_server("habitos", dados_filtrados)
  mod_perfil_server("perfil", dados_filtrados)
}
