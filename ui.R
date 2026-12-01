ui <- dashboardPage(
  title = "Hora do Cafézinho",
  freshTheme = tema_bs4,
  # NULL esconde o interruptor. FALSE ainda desenha o botão.
  dark = NULL,
  help = NULL,
  scrollToTop = TRUE,
  header = dashboardHeader(
    title = dashboardBrand(
      title = "Hora do Cafézinho",
      color = "primary",
      opacity = 1
    ),
    leftUi = tags$li(
      class = "dropdown",
      tags$div(
        class = "marca-cabecalho",
        tags$span(class = "marca-nome", "Hora do Cafézinho"),
        tags$span(
          class = "marca-sub",
          "A preferência dos americanos sobre a bebida quente mais tomada nos Estados Unidos"
        )
      )
    ),
    skin = "light",
    status = "white",
    fixed = TRUE,
    border = TRUE
  ),
  sidebar = dashboardSidebar(
    skin = "light",
    status = "primary",
    elevation = 1,
    fixed = TRUE,
    minified = FALSE,
    expandOnHover = FALSE,
    sidebarMenu(
      id = "menu",
      menuItem("Perfil Geral", tabName = "panorama", icon = icon("mug-hot"), selected = TRUE),
      menuItem("Os quatro cafés", tabName = "cafes", icon = icon("flask")),
      menuItem("Hábitos", tabName = "habitos", icon = icon("house")),
      menuItem("Quem prova", tabName = "perfil", icon = icon("users")),
      menuItem("Metodologia", tabName = "metodologia", icon = icon("book"))
    ),
    div(
      class = "sidebar-filtros",
      h4("Recorte"),
      p(
        class = "filtro-nota",
        "Vale para todas as abas. A expertise só filtra se a faixa for menor que 1–10; aí quem não respondeu sai do recorte."
      ),
      div(class = "recorte-n", textOutput("recorte_n")),
      checkboxGroupInput(
        "filtro_idade",
        "Idade",
        choices = niveis_idade,
        selected = niveis_idade
      ),
      sliderInput(
        "filtro_expertise",
        "Expertise declarada",
        min = 1,
        max = 10,
        value = c(1, 10),
        step = 1,
        ticks = TRUE
      ),
      actionButton("filtro_limpar", "Restaurar recorte", class = "btn-cafe")
    )
  ),
  footer = dashboardFooter(
    left = tags$span(
      class = "nota-rodape",
      "O público respondente não representa a população dos Estados Unidos."
    ),
    right = "Great American Coffee Taste Test, outubro de 2023 · Hoffmann e Cometeer"
  ),
  body = dashboardBody(
    tags$head(
      tags$link(rel = "stylesheet", type = "text/css", href = "custom.css")
    ),
    tabItems(
      tabItem(tabName = "panorama", mod_panorama_ui("panorama")),
      tabItem(tabName = "cafes", mod_cafes_ui("cafes")),
      tabItem(tabName = "habitos", mod_habitos_ui("habitos")),
      tabItem(tabName = "perfil", mod_perfil_ui("perfil")),
      tabItem(tabName = "metodologia", mod_metodologia_ui("metodologia"))
    )
  )
)
