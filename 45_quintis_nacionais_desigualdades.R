# ============================================================
# 45 — Quintis nacionais de renda e desigualdades entre extremos
#
# Período: 2022–2024, ano civil da notificação.
# Cenários:
# A = SINAN nacional
# B = e-SUS VS nos municípios do ES; SINAN nos demais
#
# Conjuntos:
# anual = municípios disponíveis em cada ano
# fixo  = mesmos municípios nos três anos
#
# Não imputa casos ausentes.
# Não calcula SII, CIX, intervalos de confiança ou p-valores.
# ============================================================

library(dplyr)
library(tidyr)
library(tibble)
library(readr)

executar_etapa45 <- function() {
  
  pasta <- "dados_tratados/integracao_nacional"
  pasta_relatorios <- "resultados/tabelas"
  
  arquivo_base <- file.path(
    pasta,
    "br_44_base_nacional_cenarios_2022_2024.rds"
  )
  
  arquivo_renda <- paste0(
    "dados_tratados/",
    "base_municipal_2022_com_renda.rds"
  )
  
  if (!all(file.exists(c(arquivo_base, arquivo_renda)))) {
    stop("Confira os arquivos das etapas 13 e 44.")
  }
  
  dir.create(pasta, recursive = TRUE, showWarnings = FALSE)
  dir.create(
    pasta_relatorios,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  anos <- 2022:2024
  
  message("1/5 — Lendo a base nacional e a renda de referência...")
  
  base <- as_tibble(readRDS(arquivo_base))
  referencia <- as_tibble(readRDS(arquivo_renda))
  
  campos <- c(
    "codigo_ibge", "ano", "populacao",
    "casos_a", "casos_b",
    "flag_df_parcial", "flag_territorio_mt"
  )
  
  if (!all(campos %in% names(base))) {
    stop("A base da etapa 44 não contém todas as colunas esperadas.")
  }
  
  if (!all(
    c("codigo_ibge", "renda_pc_media_2022") %in%
    names(referencia)
  )) {
    stop("Colunas de renda não encontradas.")
  }
  
  base <- base |>
    mutate(
      codigo_ibge = as.character(codigo_ibge),
      ano = as.integer(ano)
    )
  
  stopifnot(
    !anyNA(base$codigo_ibge),
    !anyNA(base$ano),
    setequal(unique(base$ano), anos),
    !anyDuplicated(base[c("codigo_ibge", "ano")])
  )
  
  for (campo in c("casos_a", "casos_b")) {
    valores <- base[[campo]]
    observados <- valores[!is.na(valores)]
    
    stopifnot(
      is.numeric(valores),
      all(is.finite(observados)),
      all(observados >= 0),
      all(observados == floor(observados))
    )
  }
  
  stopifnot(is.numeric(base$populacao))
  
  # 2. Quintis fixos definidos na referência nacional ---------
  
  message("2/5 — Definindo quintis nacionais fixos...")
  
  referencia <- referencia |>
    transmute(
      codigo_ibge = as.character(codigo_ibge),
      renda_referencia_2022 = renda_pc_media_2022
    )
  
  stopifnot(
    !anyNA(referencia$codigo_ibge),
    !anyDuplicated(referencia$codigo_ibge),
    is.numeric(referencia$renda_referencia_2022),
    !anyNA(referencia$renda_referencia_2022),
    all(is.finite(referencia$renda_referencia_2022)),
    all(referencia$renda_referencia_2022 >= 0)
  )
  
  # Cada município contribui uma vez para definir os limites.
  cortes <- as.numeric(
    quantile(
      referencia$renda_referencia_2022,
      probs = seq(0, 1, by = 0.2),
      type = 7,
      names = FALSE
    )
  )
  
  if (any(diff(cortes) <= 0)) {
    stop(
      "Há limites de quintis repetidos. ",
      "Não serão separados municípios com a mesma renda."
    )
  }
  
  referencia <- referencia |>
    mutate(
      quintil = as.integer(
        cut(
          renda_referencia_2022,
          breaks = cortes,
          include.lowest = TRUE,
          right = TRUE,
          labels = FALSE
        )
      ),
      quintil_renda = case_when(
        quintil == 1L ~ "Q1 — Menor renda",
        quintil == 5L ~ "Q5 — Maior renda",
        TRUE ~ paste0("Q", quintil)
      )
    )
  
  stopifnot(
    !anyNA(referencia$quintil),
    setequal(unique(referencia$quintil), 1:5)
  )
  
  limites <- tibble(
    quintil = 1:5,
    limite_inferior = cortes[1:5],
    limite_superior = cortes[2:6],
    inclui_limite_inferior = c(TRUE, rep(FALSE, 4))
  )
  
  distribuicao <- referencia |>
    group_by(quintil, quintil_renda) |>
    summarise(
      municipios_referencia = n(),
      menor_renda_observada = min(renda_referencia_2022),
      maior_renda_observada = max(renda_referencia_2022),
      .groups = "drop"
    )
  
  base <- base |>
    left_join(
      referencia,
      by = "codigo_ibge",
      relationship = "many-to-one"
    ) |>
    mutate(
      disponivel_ano =
        !is.na(populacao) &
        is.finite(populacao) &
        populacao > 0 &
        !is.na(casos_a) &
        !is.na(casos_b) &
        !is.na(quintil)
    )
  
  # Não exigimos os demais indicadores socioambientais
  # para esta análise específica de renda.
  painel <- base |>
    group_by(codigo_ibge) |>
    summarise(
      anos_presentes = n_distinct(ano),
      anos_disponiveis = sum(disponivel_ano),
      painel_fixo =
        n_distinct(ano) == length(anos) &&
        all(disponivel_ano),
      .groups = "drop"
    )
  
  base <- base |>
    left_join(
      painel |> select(codigo_ibge, painel_fixo),
      by = "codigo_ibge",
      relationship = "many-to-one"
    )
  
  if (!any(base$painel_fixo)) {
    stop("Nenhum município atende aos critérios do painel fixo.")
  }
  
  # 3. Construir os dois conjuntos ----------------------------
  
  message("3/5 — Calculando taxas por quintil e cenário...")
  
  selecionadas <- bind_rows(
    base |>
      filter(disponivel_ano) |>
      mutate(conjunto = "anual"),
    
    base |>
      filter(painel_fixo) |>
      mutate(conjunto = "fixo")
  )
  
  longa <- selecionadas |>
    select(
      conjunto, codigo_ibge, ano,
      quintil, quintil_renda,
      populacao, casos_a, casos_b,
      flag_df_parcial, flag_territorio_mt
    ) |>
    pivot_longer(
      cols = c(casos_a, casos_b),
      names_to = "cenario",
      values_to = "casos"
    ) |>
    mutate(
      cenario = if_else(cenario == "casos_a", "A", "B")
    )
  
  stopifnot(
    !anyNA(longa$casos),
    !anyNA(longa$populacao),
    !anyDuplicated(
      longa[c("conjunto", "codigo_ibge", "ano", "cenario")]
    )
  )
  
  taxas <- longa |>
    group_by(
      conjunto, ano, cenario, quintil, quintil_renda
    ) |>
    summarise(
      municipios = n(),
      casos_total = sum(casos),
      populacao_total = sum(populacao),
      municipios_df_parcial = sum(flag_df_parcial),
      municipios_mt_sinalizados = sum(flag_territorio_mt),
      .groups = "drop"
    ) |>
    mutate(
      taxa_100mil = 100000 * casos_total / populacao_total
    )
  
  # Exigir cinco quintis em cada combinação.
  grupos_taxas <- taxas |>
    count(conjunto, ano, cenario, name = "quintis_presentes")
  
  stopifnot(
    nrow(grupos_taxas) == 12L,
    all(grupos_taxas$quintis_presentes == 5L),
    all(is.finite(taxas$taxa_100mil))
  )
  
  # Conferência do mesmo denominador nos cenários A e B.
  denominadores <- taxas |>
    select(
      conjunto, ano, quintil, cenario,
      municipios, populacao_total
    ) |>
    pivot_wider(
      names_from = cenario,
      values_from = c(municipios, populacao_total)
    )
  
  stopifnot(
    all(denominadores$municipios_A == denominadores$municipios_B),
    all(
      denominadores$populacao_total_A ==
        denominadores$populacao_total_B
    )
  )
  
  # No painel fixo, a quantidade de municípios de cada quintil
  # deve permanecer igual nos três anos.
  conferir_fixo <- taxas |>
    filter(conjunto == "fixo") |>
    group_by(cenario, quintil) |>
    summarise(
      quantidades_distintas = n_distinct(municipios),
      .groups = "drop"
    )
  
  stopifnot(all(conferir_fixo$quantidades_distintas == 1L))
  
  # 4. Desigualdades absolutas e relativas ---------------------
  
  message("4/5 — Calculando diferenças e razões entre Q1 e Q5...")
  
  extremos <- taxas |>
    filter(quintil %in% c(1L, 5L)) |>
    select(conjunto, ano, cenario, quintil, taxa_100mil) |>
    pivot_wider(
      names_from = quintil,
      names_prefix = "taxa_q",
      values_from = taxa_100mil
    ) |>
    mutate(
      diferenca_q1_menos_q5 = taxa_q1 - taxa_q5,
      razao_q1_sobre_q5 = NA_real_
    )
  
  denominador_positivo <- extremos$taxa_q5 > 0
  
  extremos$razao_q1_sobre_q5[denominador_positivo] <-
    extremos$taxa_q1[denominador_positivo] /
    extremos$taxa_q5[denominador_positivo]
  
  extremos <- extremos |>
    mutate(
      situacao_razao = if_else(
        taxa_q5 > 0,
        "Calculada",
        "Indefinida: taxa de Q5 igual a zero"
      )
    )
  
  # Efeito da fonte dentro do mesmo quintil.
  comparacao_fontes <- taxas |>
    select(
      conjunto, ano, quintil, cenario,
      casos_total, taxa_100mil
    ) |>
    pivot_wider(
      names_from = cenario,
      values_from = c(casos_total, taxa_100mil)
    ) |>
    mutate(
      diferenca_casos_b_menos_a = casos_total_B - casos_total_A,
      diferenca_taxa_b_menos_a = taxa_100mil_B - taxa_100mil_A
    )
  
  cobertura <- selecionadas |>
    group_by(conjunto, ano) |>
    summarise(
      municipios = n(),
      populacao_comparada = sum(populacao),
      municipios_df_parcial = sum(flag_df_parcial),
      municipios_mt_sinalizados = sum(flag_territorio_mt),
      .groups = "drop"
    )
  
  # Cobertura por quintil: permite avaliar se a disponibilidade
  # dos registros difere segundo a renda municipal.
  cobertura_quintis <- base |>
    filter(!is.na(quintil)) |>
    group_by(ano, quintil, quintil_renda) |>
    summarise(
      municipios_na_base = n(),
      disponiveis_ano = sum(disponivel_ano),
      no_painel_fixo = sum(painel_fixo),
      .groups = "drop"
    ) |>
    mutate(
      percentual_disponivel =
        100 * disponiveis_ano / municipios_na_base
    )
  
  exclusoes <- base |>
    filter(!disponivel_ano | !painel_fixo) |>
    select(
      codigo_ibge, ano, quintil,
      populacao, casos_a, casos_b,
      disponivel_ano, painel_fixo
    )
  
  # Conferir totais antes/depois da agregação por quintis.
  totais_origem <- longa |>
    group_by(conjunto, ano, cenario) |>
    summarise(
      casos_origem = sum(casos),
      populacao_origem = sum(populacao),
      .groups = "drop"
    )
  
  totais_taxas <- taxas |>
    group_by(conjunto, ano, cenario) |>
    summarise(
      casos_agregados = sum(casos_total),
      populacao_agregada = sum(populacao_total),
      .groups = "drop"
    )
  
  conferencia <- left_join(
    totais_origem,
    totais_taxas,
    by = c("conjunto", "ano", "cenario"),
    relationship = "one-to-one"
  )
  
  stopifnot(
    !anyNA(conferencia),
    all(conferencia$casos_origem == conferencia$casos_agregados),
    all(
      conferencia$populacao_origem ==
        conferencia$populacao_agregada
    )
  )
  
  # 5. Salvar -------------------------------------------------
  
  message("5/5 — Salvando os resultados...")
  
  salvar_rds <- function(x, nome) {
    x <- as.data.frame(x)
    destino <- file.path(pasta, nome)
    
    saveRDS(x, destino, version = 2, compress = FALSE)
    
    if (!identical(x, readRDS(destino))) {
      stop("Falha na validação: ", destino)
    }
  }
  
  salvar_rds(base, "br_45_base_quintis_nacionais.rds")
  salvar_rds(taxas, "br_45_taxas_quintis_cenarios.rds")
  salvar_rds(extremos, "br_45_desigualdades_extremos.rds")
  
  relatorios <- list(
    br_45_limites_quintis = limites,
    br_45_distribuicao_quintis = distribuicao,
    br_45_cobertura_conjuntos = cobertura,
    br_45_cobertura_por_quintil = cobertura_quintis,
    br_45_taxas_quintis = taxas,
    br_45_desigualdades_extremos = extremos,
    br_45_comparacao_fontes = comparacao_fontes,
    br_45_fora_conjuntos = exclusoes,
    br_45_conservacao_contagens = conferencia
  )
  
  for (nome in names(relatorios)) {
    write_excel_csv2(
      relatorios[[nome]],
      file.path(pasta_relatorios, paste0(nome, ".csv"))
    )
  }
  
  writeLines(
    c(
      "ETAPA 45 — DESIGUALDADES POR RENDA MUNICIPAL",
      paste("Processamento:", Sys.Date()),
      "Quintis definidos na referência nacional de renda de 2022.",
      "Quantis tipo 7, sem ponderação populacional.",
      "Municípios com renda igual não são separados artificialmente.",
      "Limites fixos entre anos, cenários e conjuntos analisados.",
      "Taxas = soma dos casos / soma das populações * 100000.",
      "Conjunto anual: dados disponíveis em A e B no respectivo ano.",
      "Painel fixo: dados disponíveis em A e B nos três anos.",
      "Nenhum caso ausente foi convertido em zero.",
      "Disponibilidade de registros não certifica cobertura completa.",
      "O painel fixo pode selecionar municípios com maior notificação.",
      "Os resultados não representam automaticamente todo o Brasil.",
      "Diferença absoluta: taxa de Q1 menos taxa de Q5.",
      "Razão relativa: taxa de Q1 dividida pela taxa de Q5.",
      "Q1 = menor renda; Q5 = maior renda.",
      "Taxas brutas, sem padronização por idade.",
      "Pendências do DF e de Mato Grosso mantidas e contabilizadas.",
      "Estimativas exploratórias; sem IC, p-valores, SII ou CIX.",
      "Comparações ecológicas: renda municipal, não renda individual.",
      "Bases anteriores preservadas."
    ),
    file.path(pasta, "br_45_notas_metodologicas.txt")
  )
  
  cat("\nQUINTIS NACIONAIS — REFERÊNCIA DE 2022\n")
  print(as_tibble(distribuicao), n = Inf, width = Inf)
  
  cat("\nCOBERTURA DOS CONJUNTOS ANALISADOS\n")
  print(as_tibble(cobertura), n = Inf, width = Inf)
  
  cat("\nDESIGUALDADES ENTRE Q1 E Q5\n")
  print(as_tibble(extremos), n = Inf, width = Inf)
  
  message(
    "\nEtapa 45 concluída.",
    "\nTaxas por quintil e desigualdades entre extremos salvas.",
    "\nContagens conservadas e arquivos RDS relidos com sucesso."
  )
}

executar_etapa45()