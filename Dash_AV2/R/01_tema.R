# Paleta lida de www/custom.css, para os gráficos acompanharem o CSS.
# Os gráficos são desenhados na carga do app: depois de editar o CSS, recarregue.

ler_variaveis_css <- function(arquivo = "www/custom.css") {
  linhas <- readLines(arquivo, encoding = "UTF-8", warn = FALSE)
  uteis <- grepl("^\\s*--[A-Za-z0-9_-]+\\s*:", linhas)
  vars <- linhas[uteis]
  nomes <- sub("^\\s*--([A-Za-z0-9_-]+)\\s*:.*$", "\\1", vars)
  valores <- trimws(sub("^\\s*--[A-Za-z0-9_-]+\\s*:\\s*([^;]+);.*$", "\\1", vars))
  setNames(valores, nomes)
}

pegar_cor <- function(vars, nome) {
  valor <- unname(vars[[nome]])
  if (is.null(valor) || !nzchar(valor) || grepl("^var\\(", valor)) {
    stop(
      "Defina --", nome, " com um hex em www/custom.css (sem var()).",
      call. = FALSE
    )
  }
  valor
}

css_vars <- ler_variaveis_css()

cor_marca <- list(
  espresso = pegar_cor(css_vars, "espresso"),
  papel = pegar_cor(css_vars, "papel"),
  cartao = pegar_cor(css_vars, "cartao"),
  crema = pegar_cor(css_vars, "crema"),
  cobre = pegar_cor(css_vars, "cobre"),
  caramelo = pegar_cor(css_vars, "caramelo"),
  folha = pegar_cor(css_vars, "folha"),
  cereja = pegar_cor(css_vars, "cereja"),
  cafe_a = pegar_cor(css_vars, "cafe-a"),
  cafe_b = pegar_cor(css_vars, "cafe-b"),
  cafe_c = pegar_cor(css_vars, "cafe-c"),
  cafe_d = pegar_cor(css_vars, "cafe-d"),
  tinta = pegar_cor(css_vars, "tinta"),
  suave = pegar_cor(css_vars, "suave"),
  linha = pegar_cor(css_vars, "linha")
)

cor_cafes <- c(
  "Café A" = cor_marca$cafe_a,
  "Café B" = cor_marca$cafe_b,
  "Café C" = cor_marca$cafe_c,
  "Café D" = cor_marca$cafe_d
)

cor_notas <- c(
  "1" = pegar_cor(css_vars, "nota-1"),
  "2" = pegar_cor(css_vars, "nota-2"),
  "3" = pegar_cor(css_vars, "nota-3"),
  "4" = pegar_cor(css_vars, "nota-4"),
  "5" = pegar_cor(css_vars, "nota-5")
)

status_cafes <- c(
  "Café A" = "warning",
  "Café B" = "info",
  "Café C" = "primary",
  "Café D" = "danger"
)

tema_bs4 <- fresh::create_theme(
  fresh::bs4dash_status(
    primary = cor_marca$espresso,
    secondary = cor_marca$cafe_b,
    success = cor_marca$folha,
    info = cor_marca$cafe_b,
    warning = cor_marca$cobre,
    danger = cor_marca$cereja,
    light = cor_marca$papel,
    dark = cor_marca$espresso
  ),
  fresh::bs4dash_layout(
    sidebar_width = "250px",
    main_bg = cor_marca$papel,
    content_padding_x = "1.1rem",
    content_padding_y = "1rem"
  ),
  fresh::bs4dash_sidebar_light(
    bg = cor_marca$papel,
    color = cor_marca$tinta,
    hover_color = cor_marca$cobre,
    hover_bg = cor_marca$crema,
    active_color = cor_marca$cartao,
    submenu_bg = cor_marca$papel,
    submenu_color = cor_marca$tinta,
    submenu_hover_color = cor_marca$cobre,
    submenu_hover_bg = cor_marca$crema,
    submenu_active_color = cor_marca$cobre,
    submenu_active_bg = cor_marca$cartao,
    header_color = cor_marca$suave
  ),
  fresh::bs4dash_color(
    blue = cor_marca$espresso,
    lightblue = cor_marca$cobre,
    navy = cor_marca$espresso,
    cyan = cor_marca$cafe_b,
    teal = cor_marca$folha,
    olive = cor_marca$folha,
    green = cor_marca$folha,
    lime = cor_marca$folha,
    orange = cor_marca$cobre,
    yellow = cor_marca$caramelo,
    fuchsia = cor_marca$cereja,
    purple = cor_marca$cereja,
    maroon = cor_marca$espresso,
    red = cor_marca$cereja,
    black = cor_marca$espresso,
    gray_x_light = cor_marca$papel,
    gray_600 = cor_marca$suave,
    gray_800 = cor_marca$tinta,
    gray_900 = cor_marca$espresso,
    white = cor_marca$cartao
  ),
  fresh::bs4dash_font(
    family_sans_serif = '"Avenir Next", "Segoe UI", Helvetica, Arial, sans-serif',
    family_base = '"Avenir Next", "Segoe UI", Helvetica, Arial, sans-serif'
  ),
  fresh::bs4dash_yiq(
    contrasted_threshold = 165,
    text_dark = cor_marca$espresso,
    text_light = cor_marca$cartao
  )
)

tema_cafe <- function() {
  ggplot2::theme_minimal(base_size = 13) +
    ggplot2::theme(
      text = ggplot2::element_text(colour = cor_marca$tinta),
      plot.title = ggplot2::element_text(
        face = "bold",
        size = 14,
        colour = cor_marca$tinta,
        margin = ggplot2::margin(b = 2)
      ),
      plot.subtitle = ggplot2::element_text(
        size = 10.5,
        colour = cor_marca$suave,
        margin = ggplot2::margin(b = 10)
      ),
      plot.title.position = "plot",
      axis.title = ggplot2::element_blank(),
      axis.text = ggplot2::element_text(colour = cor_marca$tinta, size = 10.5),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(colour = cor_marca$linha, linewidth = 0.35),
      legend.position = "top",
      legend.title = ggplot2::element_blank(),
      legend.text = ggplot2::element_text(size = 10.5),
      strip.text = ggplot2::element_text(face = "bold", colour = cor_marca$tinta, size = 11),
      strip.background = ggplot2::element_rect(fill = cor_marca$crema, colour = NA),
      plot.background = ggplot2::element_rect(fill = NA, colour = NA),
      panel.background = ggplot2::element_rect(fill = NA, colour = NA),
      legend.background = ggplot2::element_rect(fill = NA, colour = NA),
      plot.margin = ggplot2::margin(6, 8, 6, 8)
    )
}

tema_barras_h <- function() {
  tema_cafe() +
    ggplot2::theme(
      panel.grid.major.y = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_blank(),
      plot.margin = ggplot2::margin(6, 56, 6, 8)
    )
}
