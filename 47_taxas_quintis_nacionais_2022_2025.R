# ============================================================
# 47 — Taxas por quintil nacional de renda, 2022–2025
# Cenário A: SINAN nacional
# Conjunto anual e painel fixo dos quatro anos
# ============================================================

executar_etapa47 <- function() {
  
  library(dplyr)
  library(tidyr)
  library(tibble)
  
  pasta <- "dados_tratados/integracao_nacional"
  
  arquivo_base <- file.path(
    pasta,
    "br_46_base_nacional_cenarios_2022_2025.rds"
  )
  
  arquivo_quintis <- file.path(
    pasta,
    "br_45_base_quintis_nacionais.rds"
  )
  
  if (!all(file.exists(c(arquivo_base, arquivo_quintis)))) {
    stop("Arquivos necessários ausentes. Confira as etapas 45 e 46.")
  }
  
  message("1/5 — Lendo a base e recuperando os quintis nacionais...")
  
  base <- readRDS(arquivo_base)
  anterior <- readRDS(arquivo_quintis)
  
  exigir <- function(x, campos, nome) {
    faltam <- setdiff(campos, names(x))
    
    if (length(faltam) > 0L) {
      stop(
        nome, ": campos ausentes: ",
        paste(faltam, collapse = ", ")
      )
    }
  }
  
  exigir(
    base,
    c(
      "codigo_ibge", "ano", "populacao",
      "casos_a", "flag_df_parcial", "flag_territorio_mt"
    ),
    "Base nacional"
  )
  
  exigir(
    anterior,
    c(
      "codigo_ibge", "renda_referencia_2022",
      "quintil", "quintil_renda"
    ),
    "Quintis da etapa 45"
  )
  
  # Recuperar a classificação existente, sem recalcular cortes.
  referencia <- anterior |>
    transmute(
      codigo_ibge = as.character(codigo_ibge),
      renda_referencia_2022,
      quintil = as.integer(quintil),
      quintil_renda = as.character(quintil_renda)
    ) |>
    filter(!is.na(quintil)) |>
    distinct()
  
  stopifnot(
    nrow(referencia) == 5570L,
    !anyDuplicated(referencia$codigo_ibge),
    setequal(referencia$quintil, 1:5),
    all(is.finite(referencia$renda_referencia_2022))
  )
  
  base <- base |>
    mutate(
      codigo_ibge = as.character(codigo_ibge),
      ano = as.integer(ano)
    )
  
  stopifnot(
    setequal(unique(base$ano), 2022:2025),
    !anyDuplicated(base[c("codigo_ibge", "ano")]),
    is.numeric(base$casos_a),
    is.numeric(base$populacao),
    all(
      is.na(base$casos_a) |
        (is.finite(base$casos_a) & base$casos_a >= 0)
    ),
    !anyNA(base$flag_df_parcial),
    !anyNA(base$flag_territorio_mt)
  )
  
  base <- base |>
    select(
      -any_of(c(
        "renda_referencia_2022", "quintil", "quintil_renda"
      ))
    ) |>
    left_join(
      referencia,
      by = "codigo_ibge",
      relationship = "many-to-one"
    )
  
  # 2. Definir disponibilidade e painel fixo ------------------
  
  message("2/5 — Identificando o painel fixo de 2022–2025...")
  
  base <- base |>
    mutate(
      populacao_valida =
        !is.na(populacao) &
        is.finite(populacao) &
        populacao > 0,
      
      contagem_a_valida =
        !is.na(casos_a) &
        is.finite(casos_a) &
        casos_a >= 0,
      
      renda_disponivel =
        !is.na(quintil) &
        !is.na(renda_referencia_2022),
      
      disponivel_a =
        populacao_valida &
        contagem_a_valida &
        renda_disponivel
    )
  
  painel <- base |>
    group_by(codigo_ibge) |>
    summarise(
      anos_disponiveis_a = sum(disponivel_a),
      painel_fixo_a =
        n() == 4L &&
        setequal(ano, 2022:2025) &&
        all(disponivel_a),
      .groups = "drop"
    )
  
  base <- base |>
    left_join(
      painel,
      by = "codigo_ibge",
      relationship = "many-to-one"
    )
  
  if (!any(base$painel_fixo_a)) {
    stop("Nenhum município elegível para o painel fixo.")
  }
  
  analise <- bind_rows(
    base |>
      filter(disponivel_a) |>
      mutate(conjunto = "anual"),
    
    base |>
      filter(painel_fixo_a) |>
      mutate(conjunto = "fixo")
  )
  
  cobertura <- analise |>
    group_by(conjunto, ano) |>
    summarise(
      municipios = n(),
      populacao_comparada = sum(populacao),
      casos_comparados = sum(casos_a),
      municipios_df_parcial = sum(flag_df_parcial),
      municipios_mt_sinalizados = sum(flag_territorio_mt),
      .groups = "drop"
    )
  
  disponibilidade <- base |>
    group_by(ano) |>
    summarise(
      linhas_municipais = n(),
      sem_populacao_valida = sum(!populacao_valida),
      sem_contagem_a = sum(!contagem_a_valida),
      sem_quintil = sum(!renda_disponivel),
      disponiveis_ano = sum(disponivel_a),
      no_painel_fixo = sum(painel_fixo_a),
      .groups = "drop"
    )
  
  # 3. Calcular taxas pela soma dos casos / soma da população --
  
  message("3/5 — Calculando as taxas por quintil...")
  
  taxas <- analise |>
    group_by(conjunto, ano, quintil, quintil_renda) |>
    summarise(
      municipios = n(),
      casos_total = sum(casos_a),
      populacao_total = sum(populacao),
      municipios_df_parcial = sum(flag_df_parcial),
      municipios_mt_sinalizados = sum(flag_territorio_mt),
      .groups = "drop"
    ) |>
    mutate(
      cenario = "A",
      taxa_100mil = 100000 * casos_total / populacao_total
    ) |>
    arrange(conjunto, ano, quintil)
  
  # Dois conjuntos × quatro anos × cinco quintis.
  stopifnot(
    nrow(taxas) == 40L,
    !anyDuplicated(taxas[c("conjunto", "ano", "quintil")]),
    all(is.finite(taxas$taxa_100mil)),
    all(taxas$populacao_total > 0)
  )
  
  verificar_grupos <- taxas |>
    group_by(conjunto, ano) |>
    summarise(
      cinco_quintis = setequal(quintil, 1:5),
      .groups = "drop"
    )
  
  verificar_fixo <- taxas |>
    filter(conjunto == "fixo") |>
    group_by(quintil) |>
    summarise(
      numero_contagens_distintas = n_distinct(municipios),
      .groups = "drop"
    )
  
  stopifnot(
    all(verificar_grupos$cinco_quintis),
    all(verificar_fixo$numero_contagens_distintas == 1L)
  )
  
  # Conferir se a agregação por quintil conservou os totais.
  totais_quintis <- taxas |>
    group_by(conjunto, ano) |>
    summarise(
      casos_nos_quintis = sum(casos_total),
      populacao_nos_quintis = sum(populacao_total),
      .groups = "drop"
    )
  
  conferencia <- cobertura |>
    left_join(
      totais_quintis,
      by = c("conjunto", "ano"),
      relationship = "one-to-one"
    ) |>
    mutate(
      diferenca_casos = casos_nos_quintis - casos_comparados,
      diferenca_populacao =
        populacao_nos_quintis - populacao_comparada
    )
  
  stopifnot(
    !anyNA(conferencia$diferenca_casos),
    !anyNA(conferencia$diferenca_populacao),
    all(conferencia$diferenca_casos == 0),
    all(conferencia$diferenca_populacao == 0)
  )
  
  # 4. Comparar os quintis extremos ---------------------------
  
  message("4/5 — Calculando diferenças e razões entre Q1 e Q5...")
  
  desigualdades <- taxas |>
    filter(quintil %in% c(1L, 5L)) |>
    select(conjunto, ano, cenario, quintil, taxa_100mil) |>
    pivot_wider(
      names_from = quintil,
      values_from = taxa_100mil,
      names_prefix = "taxa_q"
    ) |>
    mutate(
      diferenca_q1_menos_q5 = taxa_q1 - taxa_q5,
      razao_q1_sobre_q5 = NA_real_,
      situacao_razao = if_else(
        taxa_q5 > 0,
        "Calculada",
        "Não calculada: taxa de Q5 igual a zero"
      )
    ) |>
    arrange(conjunto, ano)
  
  pode_dividir <- desigualdades$taxa_q5 > 0
  
  desigualdades$razao_q1_sobre_q5[pode_dividir] <-
    desigualdades$taxa_q1[pode_dividir] /
    desigualdades$taxa_q5[pode_dividir]
  
  stopifnot(nrow(desigualdades) == 8L)
  
  # 5. Salvar novas bases, sem substituir etapas anteriores ---
  
  message("5/5 — Salvando e validando os resultados...")
  
  salvar_validado <- function(objeto, nome) {
    objeto <- as.data.frame(objeto)
    destino <- file.path(pasta, nome)
    
    saveRDS(objeto, destino, version = 2, compress = FALSE)
    
    if (!identical(objeto, readRDS(destino))) {
      stop("Falha ao validar: ", nome)
    }
  }
  
  resultados <- list(
    br_47_base_quintis_2022_2025 = base,
    br_47_taxas_quintis_cenario_a = taxas,
    br_47_desigualdades_extremos = desigualdades,
    br_47_cobertura_conjuntos = cobertura,
    br_47_disponibilidade = disponibilidade,
    br_47_conservacao_contagens = conferencia
  )
  
  for (nome in names(resultados)) {
    salvar_validado(
      resultados[[nome]],
      paste0(nome, ".rds")
    )
  }
  
  writeLines(
    c(
      "ETAPA 47 — QUINTIS NACIONAIS, 2022–2025",
      paste("Processamento:", Sys.Date()),
      "Cenário A: SINAN nacional nos quatro anos.",
      "Referência temporal: ano civil da notificação.",
      "Quintis municipais recuperados da etapa 45.",
      "Referência de renda: 5.570 municípios em 2022.",
      "Os quintis não foram recalculados por ano ou conjunto.",
      "Taxa: 100.000 vezes a soma dos casos / soma da população.",
      "Conjunto anual: população, renda e contagem disponíveis no ano.",
      "Painel fixo: disponibilidade nos quatro anos.",
      "A população anual varia mesmo no painel fixo.",
      "Ausência de contagem não foi convertida em zero.",
      "Disponibilidade não certifica completude da vigilância.",
      "Taxas brutas; sem padronização por idade.",
      "DF permanece com compatibilização parcial.",
      "Municípios de MT com mudanças territoriais permanecem sinalizados.",
      "Cobertura do ES no SINAN requer cautela, especialmente em 2025.",
      "Diferença: taxa de Q1 menos taxa de Q5.",
      "Razão: taxa de Q1 dividida pela taxa de Q5.",
      "Resultados A/B de 2022–2024 da etapa 45 preservados."
    ),
    file.path(pasta, "br_47_notas_metodologicas.txt")
  )
  
  cat("\nDISPONIBILIDADE DAS INFORMAÇÕES\n")
  print(as_tibble(disponibilidade), n = Inf, width = Inf)
  
  cat("\nCOBERTURA DOS CONJUNTOS ANALISADOS\n")
  print(as_tibble(cobertura), n = Inf, width = Inf)
  
  cat("\nTAXAS POR QUINTIL — PAINEL FIXO\n")
  print(
    taxas |>
      filter(conjunto == "fixo") |>
      select(
        ano, quintil_renda, municipios,
        casos_total, populacao_total, taxa_100mil
      ) |>
      as_tibble(),
    n = Inf,
    width = Inf
  )
  
  cat("\nDESIGUALDADES ENTRE Q1 E Q5\n")
  print(as_tibble(desigualdades), n = Inf, width = Inf)
  
  message(
    "\nEtapa 47 concluída.",
    "\nTaxas de 2022–2025 e painel fixo salvos.",
    "\nContagens conservadas e arquivos RDS relidos com sucesso."
  )
}

executar_etapa47()