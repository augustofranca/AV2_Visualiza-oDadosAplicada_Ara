fmt_n <- function(x) {
  format(round(x), big.mark = ".", decimal.mark = ",", scientific = FALSE, trim = TRUE)
}

fmt_pct <- function(x) {
  paste0(format(round(100 * x, 1), nsmall = 1, decimal.mark = ",", trim = TRUE), "%")
}

fmt_pct_eixo <- function(x) {
  paste0(format(round(100 * x), decimal.mark = ",", trim = TRUE), "%")
}

# O rótulo da barra mais longa entra nela; os demais ficam à direita.
rotulo_barra <- function(p) {
  p +
    geom_text(
      data = function(d) {
        corte <- max(0.16, 0.78 * max(d$pct, na.rm = TRUE))
        dplyr::filter(d, pct >= corte)
      },
      aes(label = fmt_pct(pct)),
      hjust = 1.12,
      size = 3.3,
      colour = cor_marca$cartao
    ) +
    geom_text(
      data = function(d) {
        corte <- max(0.16, 0.78 * max(d$pct, na.rm = TRUE))
        dplyr::filter(d, pct < corte)
      },
      aes(label = fmt_pct(pct)),
      hjust = -0.15,
      size = 3.3,
      colour = cor_marca$tinta
    )
}

grafico_vazio <- function(mensagem) {
  ggplot() +
    annotate(
      "text", x = 0, y = 0, label = mensagem,
      colour = cor_marca$suave, size = 4.2
    ) +
    theme_void()
}

caixa_grafico <- function(id_plot, altura = "340px", largura = 6) {
  box(
    width = largura,
    elevation = 1,
    collapsible = FALSE,
    maximizable = TRUE,
    headerBorder = FALSE,
    plotOutput(id_plot, height = altura)
  )
}

lider_geral <- function(df) {
  d <- df[!is.na(df$favorito), , drop = FALSE]
  if (!nrow(d)) {
    return(list(nome = "—", pct = NA_real_, n = 0L))
  }
  tab <- sort(table(d$favorito), decreasing = TRUE)
  tab <- tab[tab > 0]
  list(
    nome = names(tab)[[1]],
    pct = as.numeric(tab[[1]]) / sum(tab),
    n = as.integer(tab[[1]])
  )
}

grafico_barras <- function(df, coluna, titulo, subtitulo = NULL, ordem = NULL,
                           cor = cor_marca$cobre, max_itens = NULL, colorir = FALSE) {
  if (!nrow(df) || !coluna %in% names(df)) {
    return(grafico_vazio("Sem respostas neste recorte."))
  }

  d <- df %>%
    filter(!is.na(.data[[coluna]])) %>%
    count(cat = .data[[coluna]], name = "n") %>%
    mutate(cat = as.character(cat))

  if (!nrow(d)) {
    return(grafico_vazio("Sem respostas neste recorte."))
  }

  n_resp <- sum(d$n)
  if (!is.null(ordem)) {
    d <- d %>% complete(cat = ordem, fill = list(n = 0))
  }
  d$pct <- d$n / n_resp
  if (is.null(ordem) && !is.null(max_itens) && nrow(d) > max_itens) {
    d <- slice_max(d, n, n = max_itens, with_ties = FALSE)
  }
  # Em barras horizontais o primeiro nível fica embaixo. `ordem` é a leitura de cima para baixo.
  d$cat <- if (is.null(ordem)) fct_reorder(d$cat, d$n) else factor(d$cat, levels = rev(ordem))

  if (isTRUE(colorir)) {
    p <- ggplot(d, aes(n, cat, fill = cat)) +
      geom_col(width = 0.72) +
      scale_fill_manual(values = cor_cafes, guide = "none")
  } else {
    p <- ggplot(d, aes(n, cat)) +
      geom_col(width = 0.72, fill = cor)
  }

  sub <- paste0(fmt_n(n_resp), " respostas")
  if (!is.null(subtitulo)) {
    sub <- paste0(subtitulo, " · ", sub)
  }

  rotulo_barra(p) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.16))) +
    coord_cartesian(clip = "off") +
    labs(title = titulo, subtitle = sub) +
    tema_barras_h()
}

grafico_multi <- function(df, coluna, titulo, subtitulo = NULL,
                          cor = cor_marca$cobre, max_itens = NULL) {
  if (!nrow(df) || !coluna %in% names(df)) {
    return(grafico_vazio("Sem respostas neste recorte."))
  }

  n_resp <- sum(!is.na(df[[coluna]]))
  if (!n_resp) {
    return(grafico_vazio("Sem respostas neste recorte."))
  }

  d <- df %>%
    filter(!is.na(.data[[coluna]])) %>%
    separate_rows(all_of(coluna), sep = "\\s*\\|\\s*") %>%
    filter(.data[[coluna]] != "") %>%
    count(cat = .data[[coluna]], name = "n") %>%
    mutate(cat = as.character(cat), pct = n / n_resp)

  if (!is.null(max_itens) && nrow(d) > max_itens) {
    d <- slice_max(d, n, n = max_itens, with_ties = FALSE)
  }
  d$cat <- fct_reorder(d$cat, d$n)

  sub <- paste0(
    "Pode marcar mais de uma opção. O percentual é sobre quem respondeu · ",
    fmt_n(n_resp), " respostas"
  )
  if (!is.null(subtitulo)) {
    sub <- paste0(subtitulo, " · ", sub)
  }

  rotulo_barra(
    ggplot(d, aes(n, cat)) +
      geom_col(width = 0.72, fill = cor)
  ) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.16))) +
    coord_cartesian(clip = "off") +
    labs(title = titulo, subtitle = sub) +
    tema_barras_h()
}

grafico_medias <- function(df) {
  if (!nrow(df)) {
    return(grafico_vazio("Sem respostas neste recorte."))
  }

  d <- df %>%
    select(matches("^cafe_[abcd]_(amargor|acidez|preferencia)$")) %>%
    pivot_longer(
      everything(),
      names_to = c("letra", "dimensao"),
      names_pattern = "cafe_(.)_(.*)",
      values_to = "nota"
    ) %>%
    filter(!is.na(nota)) %>%
    mutate(
      cafe = factor(paste("Café", toupper(letra)), levels = niveis_cafe),
      dimensao = factor(
        dplyr::recode(dimensao, amargor = "Amargor", acidez = "Acidez", preferencia = "Preferência"),
        levels = c("Amargor", "Acidez", "Preferência")
      )
    ) %>%
    group_by(cafe, dimensao) %>%
    summarise(media = mean(nota), .groups = "drop")

  if (!nrow(d)) {
    return(grafico_vazio("Sem notas neste recorte."))
  }

  ggplot(d, aes(dimensao, media, fill = cafe)) +
    geom_col(position = position_dodge(width = 0.76), width = 0.7) +
    geom_text(
      aes(label = format(round(media, 2), decimal.mark = ",", nsmall = 2)),
      position = position_dodge(width = 0.76),
      vjust = -0.35,
      size = 3,
      colour = cor_marca$tinta
    ) +
    scale_y_continuous(limits = c(0, 5.7), breaks = 1:5) +
    scale_fill_manual(values = cor_cafes) +
    labs(
      title = "Média de amargor, acidez e preferência",
      subtitle = "Escala de 1 a 5, entre quem deu nota."
    ) +
    tema_cafe()
}

grafico_likert <- function(df) {
  if (!nrow(df)) {
    return(grafico_vazio("Sem respostas neste recorte."))
  }

  d <- df %>%
    select(cafe_a_preferencia, cafe_b_preferencia, cafe_c_preferencia, cafe_d_preferencia) %>%
    pivot_longer(everything(), names_to = "cafe", values_to = "nota") %>%
    filter(!is.na(nota)) %>%
    mutate(
      cafe = factor(
        dplyr::recode(
          cafe,
          cafe_a_preferencia = "Café A",
          cafe_b_preferencia = "Café B",
          cafe_c_preferencia = "Café C",
          cafe_d_preferencia = "Café D"
        ),
        levels = niveis_cafe
      ),
      nota = factor(as.integer(nota), levels = 1:5)
    ) %>%
    count(cafe, nota, name = "n") %>%
    complete(cafe, nota, fill = list(n = 0)) %>%
    group_by(cafe) %>%
    mutate(pct = ifelse(sum(n) == 0, 0, n / sum(n))) %>%
    ungroup()

  if (!sum(d$n)) {
    return(grafico_vazio("Sem notas de preferência neste recorte."))
  }

  ggplot(d, aes(pct, cafe, fill = nota)) +
    geom_col(width = 0.68) +
    scale_x_continuous(labels = fmt_pct_eixo, expand = c(0, 0)) +
    scale_fill_manual(values = cor_notas, name = "Nota") +
    labs(
      title = "Preferência pessoal, nota por nota",
      subtitle = "Fatia de cada nota. 1 é a mais baixa e 5, a mais alta."
    ) +
    tema_cafe() +
    theme(legend.title = element_text(colour = cor_marca$suave, size = 10.5))
}

grafico_confrontos <- function(df) {
  if (!nrow(df)) {
    return(grafico_vazio("Sem respostas neste recorte."))
  }

  abc <- df %>%
    filter(!is.na(escolha_abc)) %>%
    mutate(escolha = as.character(escolha_abc)) %>%
    count(escolha, name = "n") %>%
    mutate(confronto = "Entre A, B e C", pct = n / sum(n))

  ad <- df %>%
    filter(!is.na(escolha_ad)) %>%
    mutate(escolha = as.character(escolha_ad)) %>%
    count(escolha, name = "n") %>%
    mutate(confronto = "Entre A e D", pct = n / sum(n))

  d <- bind_rows(abc, ad)
  if (!nrow(d)) {
    return(grafico_vazio("Sem escolhas forçadas neste recorte."))
  }

  d$escolha <- factor(d$escolha, levels = rev(niveis_cafe))
  d$confronto <- factor(d$confronto, levels = c("Entre A, B e C", "Entre A e D"))

  rotulo_barra(
    ggplot(d, aes(n, escolha, fill = escolha)) +
      geom_col(width = 0.68) +
      scale_fill_manual(values = cor_cafes, guide = "none", drop = FALSE)
  ) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.16))) +
    facet_wrap(~ confronto, ncol = 1, scales = "free_y") +
    coord_cartesian(clip = "off") +
    labs(
      title = "Escolhas forçadas",
      subtitle = "Preferência direta, depois das notas."
    ) +
    tema_barras_h()
}

grafico_favorito_por <- function(df, coluna, titulo, ordem = NULL) {
  if (!nrow(df) || !coluna %in% names(df)) {
    return(grafico_vazio("Sem respostas neste recorte."))
  }

  d <- df %>%
    filter(!is.na(.data[[coluna]]), !is.na(favorito)) %>%
    mutate(grupo = as.character(.data[[coluna]]), favorito = as.character(favorito)) %>%
    count(grupo, favorito, name = "n") %>%
    complete(grupo, favorito = niveis_cafe, fill = list(n = 0)) %>%
    group_by(grupo) %>%
    mutate(pct = ifelse(sum(n) == 0, 0, n / sum(n))) %>%
    ungroup()

  if (!nrow(d) || !sum(d$n)) {
    return(grafico_vazio("Sem favorito neste recorte."))
  }

  if (is.null(ordem)) {
    totais <- d %>% group_by(grupo) %>% summarise(total = sum(n), .groups = "drop")
    d$grupo <- factor(d$grupo, levels = totais$grupo[order(totais$total)])
  } else {
    d$grupo <- factor(d$grupo, levels = rev(ordem))
  }
  d$favorito <- factor(d$favorito, levels = niveis_cafe)

  ggplot(d, aes(pct, grupo, fill = favorito)) +
    geom_col(width = 0.72) +
    scale_x_continuous(labels = fmt_pct_eixo, expand = c(0, 0)) +
    scale_fill_manual(values = cor_cafes) +
    labs(
      title = titulo,
      subtitle = "Percentual dentro de cada grupo, entre quem escolheu um favorito geral."
    ) +
    tema_cafe()
}

pct_sim <- function(x) {
  respondidos <- x[!is.na(x)]
  if (!length(respondidos)) {
    return(NA_real_)
  }
  mean(respondidos == "Sim")
}
