ui <- dashboardPage(
  title = "Prova dos quatro cafés",
  freshTheme = tema_bs4,
  dark = FALSE,
  scrollToTop = TRUE,
  header = dashboardHeader(
    title = dashboardBrand(
      title = "Quatro cafés",
      color = "primary",
      opacity = 1
    ),
    skin = "light",
    status = "white",
    fixed = TRUE,
    border = TRUE,
    controlbarIcon = icon("sliders")
  ),
  sidebar = dashboardSidebar(
    skin = "light",
    status = "primary",
    elevation = 1,
    fixed = TRUE,
    minified = TRUE,
    expandOnHover = TRUE,
    sidebarMenu(
      id = "menu",
      menuItem("Panorama", tabName = "panorama", icon = icon("mug-hot"), selected = TRUE),
      menuItem("Os quatro cafés", tabName = "cafes", icon = icon("flask")),
      menuItem("Hábitos", tabName = "habitos", icon = icon("house")),
      menuItem("Quem prova", tabName = "perfil", icon = icon("users"))
    )
  ),
  controlbar = dashboardControlbar(
    id = "filtros",
    width = 300,
    collapsed = TRUE,
    overlay = FALSE,
    skin = "light",
    pinned = TRUE,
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
    checkboxGroupInput(
      "filtro_genero",
      "Gênero",
      choices = niveis_genero,
      selected = niveis_genero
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
  ),
  footer = dashboardFooter(
    left = "Great American Coffee Taste Test, outubro de 2023",
    right = "Hoffmann e Cometeer"
  ),
  body = dashboardBody(
    tags$head(
      tags$link(rel = "stylesheet", type = "text/css", href = "custom.css")
    ),
    tabItems(
      tabItem(tabName = "panorama", mod_panorama_ui("panorama")),
      tabItem(tabName = "cafes", mod_cafes_ui("cafes")),
      tabItem(tabName = "habitos", mod_habitos_ui("habitos")),
      tabItem(tabName = "perfil", mod_perfil_ui("perfil"))
    )
  )
)
