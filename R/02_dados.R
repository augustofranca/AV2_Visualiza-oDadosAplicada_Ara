# Lê coffee_survey.csv e entrega `dados`, uma linha por resposta, com rótulos
# em português. Perguntas de múltipla escolha usam " | " entre as opções,
# porque alguns rótulos originais já contêm vírgula.

traduzir_um <- function(x, mapa) {
  x <- as.character(x)
  out <- unname(mapa[x])
  faltou <- is.na(out) & !is.na(x)
  out[faltou] <- x[faltou]
  out
}

traduzir_multi <- function(x, mapa) {
  chaves <- names(mapa)
  chaves <- chaves[order(nchar(chaves), decreasing = TRUE)]
  vapply(as.character(x), function(texto) {
    if (is.na(texto) || !nzchar(texto)) {
      return(NA_character_)
    }
    resto <- texto
    achados <- character()
    for (chave in chaves) {
      if (grepl(chave, resto, fixed = TRUE)) {
        achados <- c(achados, unname(mapa[[chave]]))
        resto <- gsub(chave, "", resto, fixed = TRUE)
      }
    }
    resto <- stringr::str_squish(gsub("[,|/]+", " ", resto))
    if (nzchar(resto)) {
      achados <- c(achados, resto)
    }
    if (length(achados) == 0) NA_character_ else paste(achados, collapse = " | ")
  }, FUN.VALUE = character(1), USE.NAMES = FALSE)
}

avisar_fora_do_mapa <- function(x, niveis, campo) {
  sobra <- setdiff(unique(stats::na.omit(as.character(x))), niveis)
  if (length(sobra)) {
    warning(
      campo, ": valores fora do mapa: ", paste(sobra, collapse = " | "),
      call. = FALSE
    )
  }
}

mapa_idade <- c(
  "<18 years old" = "Menos de 18",
  "18-24 years old" = "18–24",
  "25-34 years old" = "25–34",
  "35-44 years old" = "35–44",
  "45-54 years old" = "45–54",
  "55-64 years old" = "55–64",
  ">65 years old" = "65 ou mais"
)

mapa_xicaras <- c(
  "Less than 1" = "Menos de 1",
  "1" = "1",
  "2" = "2",
  "3" = "3",
  "4" = "4",
  "More than 4" = "Mais de 4"
)

mapa_onde <- c(
  "At home" = "Em casa",
  "At the office" = "No trabalho",
  "At a cafe" = "Na cafeteria",
  "On the go" = "Em trânsito",
  "None of these" = "Nenhum desses"
)

mapa_preparo <- c(
  "Pour over" = "Coado",
  "Espresso" = "Espresso",
  "French press" = "Prensa francesa",
  "Coffee brewing machine (e.g. Mr. Coffee)" = "Cafeteira elétrica",
  "Cold brew" = "Cold brew",
  "Pod/capsule machine (e.g. Keurig/Nespresso)" = "Cápsula",
  "Coffee extract (e.g. Cometeer)" = "Extrato",
  "Instant coffee" = "Instantâneo",
  "Bean-to-cup machine" = "Máquina de grão",
  "Other" = "Outro"
)

mapa_bebida <- c(
  "Pourover" = "Coado",
  "Latte" = "Latte",
  "Regular drip coffee" = "Filtrado",
  "Cappuccino" = "Cappuccino",
  "Espresso" = "Espresso",
  "Cortado" = "Cortado",
  "Americano" = "Americano",
  "Iced coffee" = "Café gelado",
  "Mocha" = "Mocha",
  "Cold brew" = "Cold brew",
  "Blended drink (e.g. Frappuccino)" = "Bebida batida",
  "Other" = "Outro"
)

mapa_estilo <- c(
  "Fruity" = "Frutado",
  "Chocolatey" = "Achocolatado",
  "Full Bodied" = "Encorpado",
  "Bright" = "Brilhante",
  "Nutty" = "Amendoado",
  "Sweet" = "Doce",
  "Caramalized" = "Caramelo",
  "Juicy" = "Suculento",
  "Bold" = "Intenso",
  "Floral" = "Floral",
  "Complex" = "Complexo",
  "Light" = "Leve"
)

mapa_intensidade <- c(
  "Weak" = "Fraca",
  "Somewhat light" = "Um pouco suave",
  "Medium" = "Média",
  "Somewhat strong" = "Um pouco forte",
  "Very strong" = "Muito forte"
)

mapa_torra <- c(
  "Nordic" = "Nórdica",
  "Blonde" = "Blonde",
  "Light" = "Clara",
  "Medium" = "Média",
  "Dark" = "Escura",
  "French" = "Francesa",
  "Italian" = "Italiana"
)

mapa_cafe <- c(
  "Coffee A" = "Café A",
  "Coffee B" = "Café B",
  "Coffee C" = "Café C",
  "Coffee D" = "Café D"
)

mapa_trabalho <- c(
  "I primarily work from home" = "Principalmente em casa",
  "I primarily work in person" = "Principalmente presencial",
  "I do a mix of both" = "Híbrido"
)

mapa_gasto <- c(
  "<$20" = "Menos de US$ 20",
  "$20-$40" = "US$ 20–40",
  "$40-$60" = "US$ 40–60",
  "$60-$80" = "US$ 60–80",
  "$80-$100" = "US$ 80–100",
  ">$100" = "Mais de US$ 100"
)

mapa_equipamento <- c(
  "Less than $20" = "Menos de US$ 20",
  "$20-$50" = "US$ 20–50",
  "$50-$100" = "US$ 50–100",
  "$100-$300" = "US$ 100–300",
  "$300-$500" = "US$ 300–500",
  "$500-$1000" = "US$ 500–1.000",
  "More than $1,000" = "Mais de US$ 1.000"
)

mapa_motivo <- c(
  "It tastes good" = "Pelo sabor",
  "I need the caffeine" = "Pela cafeína",
  "I need the ritual" = "Pelo ritual",
  "It makes me go to the bathroom" = "Pelo efeito no intestino",
  "Other" = "Outro"
)

mapa_sim_nao <- c("Yes" = "Sim", "No" = "Não")

mapa_genero <- c(
  "Male" = "Homem",
  "Female" = "Mulher",
  "Non-binary" = "Não binário",
  "Other (please specify)" = "Outro",
  "Prefer not to say" = "Prefere não dizer"
)

mapa_escolaridade <- c(
  "Less than high school" = "Fundamental",
  "High school graduate" = "Ensino médio",
  "Some college or associate's degree" = "Superior incompleto",
  "Bachelor's degree" = "Graduação",
  "Master's degree" = "Mestrado",
  "Doctorate or professional degree" = "Doutorado"
)

mapa_etnia <- c(
  "White/Caucasian" = "Branca",
  "Asian/Pacific Islander" = "Asiática ou das ilhas do Pacífico",
  "Hispanic/Latino" = "Hispânica ou latina",
  "Black/African American" = "Negra",
  "Native American/Alaska Native" = "Indígena",
  "Other (please specify)" = "Outra"
)

mapa_ocupacao <- c(
  "Employed full-time" = "Tempo integral",
  "Employed part-time" = "Tempo parcial",
  "Student" = "Estuda",
  "Unemployed" = "Sem emprego",
  "Retired" = "Aposentadoria",
  "Homemaker" = "Trabalho doméstico"
)

mapa_afiliacao <- c(
  "Democrat" = "Democrata",
  "Independent" = "Independente",
  "Republican" = "Republicano",
  "No affiliation" = "Sem filiação"
)

niveis_idade <- unname(mapa_idade)
niveis_xicaras <- unname(mapa_xicaras)
niveis_intensidade <- unname(mapa_intensidade)
niveis_torra <- unname(mapa_torra)
niveis_cafe <- unname(mapa_cafe)
niveis_gasto <- unname(mapa_gasto)
niveis_equipamento <- unname(mapa_equipamento)
niveis_genero <- unname(mapa_genero)
niveis_escolaridade <- unname(mapa_escolaridade)
niveis_ocupacao <- unname(mapa_ocupacao)
niveis_trabalho <- unname(mapa_trabalho)
niveis_afiliacao <- unname(mapa_afiliacao)

como_numero <- function(x) suppressWarnings(as.numeric(x))

bruto <- readr::read_csv(
  "coffee_survey.csv",
  na = c("", "NA"),
  show_col_types = FALSE,
  locale = readr::locale(encoding = "UTF-8")
)
bruto <- bruto[, !grepl("^\\.\\.\\.", names(bruto)), drop = FALSE]

if (!"submission_id" %in% names(bruto)) {
  stop("coffee_survey.csv sem a coluna submission_id.", call. = FALSE)
}

dados <- bruto %>%
  transmute(
    id = submission_id,
    idade = traduzir_um(age, mapa_idade),
    xicaras = traduzir_um(cups, mapa_xicaras),
    onde = traduzir_multi(where_drink, mapa_onde),
    preparo = traduzir_multi(brew, mapa_preparo),
    bebida = traduzir_um(favorite, mapa_bebida),
    adicoes = traduzir_multi(additions, c(
      "No - just black" = "Só preto",
      "Milk, dairy alternative, or coffee creamer" = "Leite ou creamer",
      "Sugar or sweetener" = "Açúcar ou adoçante",
      "Flavor syrup" = "Xarope",
      "Other" = "Outro"
    )),
    estilo = traduzir_um(style, mapa_estilo),
    intensidade = traduzir_um(strength, mapa_intensidade),
    torra = traduzir_um(roast_level, mapa_torra),
    expertise = como_numero(expertise),
    cafe_a_amargor = como_numero(coffee_a_bitterness),
    cafe_a_acidez = como_numero(coffee_a_acidity),
    cafe_a_preferencia = como_numero(coffee_a_personal_preference),
    cafe_b_amargor = como_numero(coffee_b_bitterness),
    cafe_b_acidez = como_numero(coffee_b_acidity),
    cafe_b_preferencia = como_numero(coffee_b_personal_preference),
    cafe_c_amargor = como_numero(coffee_c_bitterness),
    cafe_c_acidez = como_numero(coffee_c_acidity),
    cafe_c_preferencia = como_numero(coffee_c_personal_preference),
    cafe_d_amargor = como_numero(coffee_d_bitterness),
    cafe_d_acidez = como_numero(coffee_d_acidity),
    cafe_d_preferencia = como_numero(coffee_d_personal_preference),
    escolha_abc = traduzir_um(prefer_abc, mapa_cafe),
    escolha_ad = traduzir_um(prefer_ad, mapa_cafe),
    favorito = traduzir_um(prefer_overall, mapa_cafe),
    trabalho = traduzir_um(wfh, mapa_trabalho),
    gasto_mensal = traduzir_um(total_spend, mapa_gasto),
    motivo = traduzir_multi(why_drink, mapa_motivo),
    gosta_sabor = traduzir_um(taste, mapa_sim_nao),
    conhece_origem = traduzir_um(know_source, mapa_sim_nao),
    gasto_equipamento = traduzir_um(spent_equipment, mapa_equipamento),
    vale_equipamento = traduzir_um(value_equipment, mapa_sim_nao),
    genero = traduzir_um(gender, mapa_genero),
    escolaridade = traduzir_um(education_level, mapa_escolaridade),
    etnia = traduzir_um(ethnicity_race, mapa_etnia),
    ocupacao = traduzir_um(employment_status, mapa_ocupacao),
    afiliacao = traduzir_um(political_affiliation, mapa_afiliacao)
  )

avisar_fora_do_mapa(dados$idade, niveis_idade, "idade")
avisar_fora_do_mapa(dados$xicaras, niveis_xicaras, "xicaras")
avisar_fora_do_mapa(dados$intensidade, niveis_intensidade, "intensidade")
avisar_fora_do_mapa(dados$torra, niveis_torra, "torra")
avisar_fora_do_mapa(dados$favorito, niveis_cafe, "favorito")
avisar_fora_do_mapa(dados$genero, niveis_genero, "genero")
avisar_fora_do_mapa(dados$escolaridade, niveis_escolaridade, "escolaridade")
avisar_fora_do_mapa(dados$gasto_mensal, niveis_gasto, "gasto_mensal")
avisar_fora_do_mapa(dados$gasto_equipamento, niveis_equipamento, "gasto_equipamento")

dados <- dados %>%
  mutate(
    idade = factor(idade, levels = niveis_idade),
    xicaras = factor(xicaras, levels = niveis_xicaras),
    intensidade = factor(intensidade, levels = niveis_intensidade),
    torra = factor(torra, levels = niveis_torra),
    favorito = factor(favorito, levels = niveis_cafe),
    escolha_abc = factor(escolha_abc, levels = c("Café A", "Café B", "Café C")),
    escolha_ad = factor(escolha_ad, levels = c("Café A", "Café D")),
    gasto_mensal = factor(gasto_mensal, levels = niveis_gasto),
    gasto_equipamento = factor(gasto_equipamento, levels = niveis_equipamento),
    genero = factor(genero, levels = niveis_genero),
    escolaridade = factor(escolaridade, levels = niveis_escolaridade),
    ocupacao = factor(ocupacao, levels = niveis_ocupacao),
    trabalho = factor(trabalho, levels = niveis_trabalho),
    afiliacao = factor(afiliacao, levels = niveis_afiliacao)
  )

message("Base carregada: ", nrow(dados), " respostas.")
