# ============================================================
# 46 — Ampliar a base nacional para 2022–2025
# A: SINAN nacional, 2022–2025
# B: substituição pelo e-SUS VS no ES, somente 2022–2024
# Preserva os arquivos das etapas anteriores.
# ============================================================

executar_etapa46 <- function() {
  
  library(dplyr)
  library(tibble)
  
  pasta <- "dados_tratados/integracao_nacional"
  dir.create(pasta, recursive = TRUE, showWarnings = FALSE)
  
  caminhos <- c(
    base = file.path(
      pasta,
      "br_44_base_nacional_cenarios_2022_2024.rds"
    ),
    casos = file.path(
      pasta,
      "br_40_sinan_municipal_ano_notificacao.rds"
    ),
    populacao = "dados_tratados/populacao_ms_2022_2025.rds",
    contexto = "dados_tratados/base_municipal_2022_com_renda.rds"
  )
  
  if (!all(file.exists(caminhos))) {
    stop(
      "Arquivos não encontrados:\n",
      paste(caminhos[!file.exists(caminhos)], collapse = "\n")
    )
  }
  
  message("1/5 — Lendo as bases já preparadas...")
  
  anterior <- readRDS(caminhos[["base"]])
  casos <- readRDS(caminhos[["casos"]])
  populacao <- readRDS(caminhos[["populacao"]])
  contexto <- readRDS(caminhos[["contexto"]])
  
  indicadores <- c(
    "renda_pc_media_2022",
    "taxa_analfabetismo",
    "pct_sem_coleta_lixo",
    "pct_sem_rede_agua",
    "pct_sem_rede_nem_septica"
  )
  
  exigir <- function(x, campos, nome) {
    faltam <- setdiff(campos, names(x))
    if (length(faltam) > 0L) {
      stop(nome, ": campos ausentes: ", paste(faltam, collapse = ", "))
    }
  }
  
  exigir(
    anterior,
    c("codigo_ibge", "ano", "casos_a", "casos_b"),
    "Base da etapa 44"
  )
  
  exigir(
    casos,
    c(
      "ano", "codigo_datasus_original",
      "casos_provaveis_operacional",
      "registros_classificacao_10_12"
    ),
    "Contagens nacionais"
  )
  
  exigir(
    populacao,
    c("codigo_ibge", "ano", "populacao"),
    "População"
  )
  
  exigir(
    contexto,
    c("codigo_ibge", "municipio_uf", indicadores),
    "Contexto municipal"
  )
  
  stopifnot(
    setequal(unique(anterior$ano), 2022:2024),
    !anyDuplicated(anterior[c("codigo_ibge", "ano")])
  )
  
  # 2. Compatibilizar os códigos de residência de 2025 ---------
  
  message("2/5 — Compatibilizando os códigos de residência...")
  
  cadastro <- populacao |>
    transmute(codigo_ibge = as.character(codigo_ibge)) |>
    distinct() |>
    mutate(codigo_datasus = substr(codigo_ibge, 1, 6))
  
  stopifnot(
    !anyNA(cadastro$codigo_ibge),
    all(grepl("^[0-9]{7}$", cadastro$codigo_ibge)),
    !anyDuplicated(cadastro$codigo_datasus)
  )
  
  # Apenas as correspondências parciais já utilizadas.
  codigos_df <- c(
    "539902", "539903", "539904", "539905",
    "539906", "539907", "539908", "539909",
    "539910", "539912", "539914", "539915",
    "539916", "539918", "539919", "539920",
    "539921", "539924", "539926", "539927"
  )
  
  casos_2025 <- casos |>
    filter(ano == 2025) |>
    mutate(
      codigo_datasus = trimws(
        as.character(codigo_datasus_original)
      ),
      codigo_datasus = na_if(codigo_datasus, "")
    )
  
  stopifnot(
    nrow(casos_2025) > 0L,
    !anyNA(casos_2025$casos_provaveis_operacional),
    !anyNA(casos_2025$registros_classificacao_10_12),
    all(is.finite(casos_2025$casos_provaveis_operacional)),
    all(is.finite(casos_2025$registros_classificacao_10_12)),
    all(casos_2025$casos_provaveis_operacional >= 0),
    all(casos_2025$registros_classificacao_10_12 >= 0)
  )
  
  cruzamento <- casos_2025 |>
    left_join(
      cadastro,
      by = "codigo_datasus",
      relationship = "many-to-one"
    ) |>
    mutate(
      situacao_codigo = case_when(
        !is.na(codigo_ibge) ~ "Correspondência direta",
        codigo_datasus %in% codigos_df ~
          "DF: agregação parcial já utilizada",
        is.na(codigo_datasus) ~ "Residência ausente",
        TRUE ~ "Código sem correspondência"
      ),
      codigo_ibge = if_else(
        is.na(codigo_ibge) & codigo_datasus %in% codigos_df,
        "5300108",
        codigo_ibge
      )
    )
  
  pendencias <- cruzamento |>
    filter(is.na(codigo_ibge))
  
  municipal <- cruzamento |>
    filter(!is.na(codigo_ibge)) |>
    group_by(codigo_ibge) |>
    summarise(
      casos_sinan = sum(casos_provaveis_operacional),
      classificados_sinan = sum(registros_classificacao_10_12),
      .groups = "drop"
    )
  
  # 3. Construir as linhas municipais de 2025 ------------------
  
  message("3/5 — Acrescentando população e indicadores...")
  
  pop_2025 <- populacao |>
    filter(ano == 2025) |>
    transmute(
      codigo_ibge = as.character(codigo_ibge),
      ano = 2025L,
      populacao
    )
  
  contexto_2022 <- contexto |>
    transmute(
      codigo_ibge = as.character(codigo_ibge),
      municipio = municipio_uf,
      across(all_of(indicadores))
    )
  
  stopifnot(
    nrow(pop_2025) > 0L,
    !anyDuplicated(pop_2025$codigo_ibge),
    !anyDuplicated(contexto_2022$codigo_ibge),
    all(municipal$codigo_ibge %in% pop_2025$codigo_ibge)
  )
  
  nova <- pop_2025 |>
    left_join(
      contexto_2022,
      by = "codigo_ibge",
      relationship = "one-to-one"
    ) |>
    left_join(
      municipal,
      by = "codigo_ibge",
      relationship = "one-to-one"
    ) |>
    mutate(
      uf = substr(codigo_ibge, 1, 2),
      residente_es = uf == "32",
      populacao_valida =
        !is.na(populacao) & is.finite(populacao) & populacao > 0,
      contexto_completo = if_all(
        all_of(indicadores),
        ~ !is.na(.x) & is.finite(.x)
      ),
      tem_contagem_sinan = !is.na(casos_sinan),
      
      # A ausência da fonte estadual de 2025 não significa zero.
      casos_es = NA_real_,
      classificados_es = NA_real_,
      tem_contagem_es = FALSE,
      
      casos_a = casos_sinan,
      classificados_a = classificados_sinan,
      casos_b = NA_real_,
      classificados_b = NA_real_,
      
      fonte_a = "SINAN nacional",
      fonte_b = NA_character_,
      
      flag_df_parcial = codigo_ibge == "5300108",
      flag_territorio_mt = codigo_ibge %in% c(
        "5101837", "5106240", "5107925"
      ),
      suporte_comum = FALSE,
      ano_contexto = 2022L,
      referencia_temporal = "Ano civil da notificação",
      
      taxa_a_100mil = NA_real_,
      taxa_b_100mil = NA_real_,
      diferenca_casos_b_menos_a = NA_real_,
      diferenca_taxa_b_menos_a = NA_real_
    )
  
  calcular <- nova$populacao_valida & nova$tem_contagem_sinan
  
  nova$taxa_a_100mil[calcular] <-
    100000 * nova$casos_a[calcular] / nova$populacao[calcular]
  
  # Boa Esperança do Norte permanece sem contexto de 2022.
  nova$municipio[
    nova$codigo_ibge == "5101837" & is.na(nova$municipio)
  ] <- "Boa Esperança do Norte - MT"
  
  base <- bind_rows(anterior, nova) |>
    arrange(codigo_ibge, ano) |>
    mutate(
      cenario_b_disponivel = ano %in% 2022:2024,
      flag_es_2025_cobertura_pendente =
        ano == 2025 & substr(codigo_ibge, 1, 2) == "32"
    )
  
  # 4. Validar a conservação das contagens --------------------
  
  message("4/5 — Conferindo contagens e cobertura...")
  
  conferencia <- tibble(
    ano = 2025L,
    casos_entrada = sum(casos_2025$casos_provaveis_operacional),
    casos_integrados = sum(nova$casos_a, na.rm = TRUE),
    casos_sem_correspondencia =
      sum(pendencias$casos_provaveis_operacional),
    classificados_entrada =
      sum(casos_2025$registros_classificacao_10_12),
    classificados_integrados =
      sum(nova$classificados_a, na.rm = TRUE),
    classificados_sem_correspondencia =
      sum(pendencias$registros_classificacao_10_12)
  ) |>
    mutate(
      diferenca_casos = casos_entrada -
        casos_integrados - casos_sem_correspondencia,
      diferenca_classificados = classificados_entrada -
        classificados_integrados - classificados_sem_correspondencia
    )
  
  stopifnot(
    !anyDuplicated(base[c("codigo_ibge", "ano")]),
    setequal(unique(base$ano), 2022:2025),
    conferencia$diferenca_casos == 0,
    conferencia$diferenca_classificados == 0,
    all(is.na(base$casos_b[base$ano == 2025])),
    all(is.na(nova$casos_a[!nova$tem_contagem_sinan]))
  )
  
  resumo <- base |>
    group_by(ano) |>
    summarise(
      linhas_municipais = n(),
      com_populacao = sum(populacao_valida),
      com_contagem_a = sum(!is.na(casos_a)),
      com_contagem_b = sum(!is.na(casos_b)),
      sem_contexto_completo = sum(!contexto_completo),
      casos_a_integrados = sum(casos_a, na.rm = TRUE),
      .groups = "drop"
    )
  
  # 5. Salvar novos arquivos e reler para validar --------------
  
  message("5/5 — Salvando e validando os arquivos...")
  
  salvar_validado <- function(objeto, nome) {
    objeto <- as.data.frame(objeto)
    destino <- file.path(pasta, nome)
    
    saveRDS(objeto, destino, version = 2, compress = FALSE)
    
    if (!identical(objeto, readRDS(destino))) {
      stop("Falha na validação do arquivo: ", nome)
    }
  }
  
  salvar_validado(
    base,
    "br_46_base_nacional_cenarios_2022_2025.rds"
  )
  
  salvar_validado(
    pendencias,
    "br_46_pendencias_codigos_2025.rds"
  )
  
  salvar_validado(
    conferencia,
    "br_46_conservacao_contagens_2025.rds"
  )
  
  writeLines(
    c(
      "ETAPA 46 — BASE NACIONAL 2022–2025",
      paste("Processamento:", Sys.Date()),
      "Referência temporal: ano civil da notificação.",
      "Cenário A: SINAN nacional em 2022–2025.",
      "Cenário B: disponível somente em 2022–2024.",
      "Cenário B de 2025 mantido ausente, sem preenchimento pelo A.",
      "Cobertura do ES no SINAN de 2025 permanece pendente.",
      "Ausência de contagem municipal não foi convertida em zero.",
      "Indicadores contextuais mantidos na referência de 2022.",
      "Compatibilização do DF permanece parcial.",
      "Mudanças territoriais de MT permanecem sinalizadas.",
      "Contagens sem correspondência preservadas em arquivo próprio.",
      "O painel fixo dos quatro anos ainda será recalculado.",
      "Bases das etapas anteriores preservadas."
    ),
    file.path(pasta, "br_46_notas_metodologicas.txt")
  )
  
  cat("\nCOBERTURA DA BASE NACIONAL\n")
  print(as_tibble(resumo), n = Inf, width = Inf)
  
  cat("\nCONSERVAÇÃO DAS CONTAGENS DE 2025\n")
  print(as_tibble(conferencia), n = Inf, width = Inf)
  
  cat("\nPENDÊNCIAS DE CÓDIGO EM 2025\n")
  print(
    pendencias |>
      select(
        codigo_datasus,
        casos_provaveis_operacional,
        situacao_codigo
      ) |>
      as_tibble(),
    n = Inf,
    width = Inf
  )
  
  message(
    "\nEtapa 46 concluída.",
    "\nBase nacional ampliada para 2022–2025.",
    "\nCenário B de 2025 permanece ausente.",
    "\nPróxima etapa: taxas por quintil e painel fixo dos quatro anos."
  )
}

executar_etapa46()