# ============================================================
# 44 — Base nacional com cenários de fonte
#
# A: SINAN nacional
# B: e-SUS VS para residentes do ES; SINAN para demais municípios
#
# Referência temporal: ano civil da notificação, 2022–2024.
# Não soma fontes. Não transforma ausência de registros em zero.
# Preserva os arquivos anteriores.
# ============================================================

library(dplyr)
library(tidyr)
library(tibble)
library(readr)

executar_etapa44 <- function() {
  
  pasta_saida <- "dados_tratados/integracao_nacional"
  pasta_relatorios <- "resultados/tabelas"
  
  entradas <- c(
    sinan = file.path(
      pasta_saida,
      "br_40_sinan_municipal_ano_notificacao.rds"
    ),
    es = paste0(
      "dados_tratados/dengue_es/",
      "es_36_contagens_municipais_duas_datas.rds"
    ),
    populacao = "dados_tratados/populacao_ms_2022_2025.rds",
    contexto = "dados_tratados/base_municipal_2022_com_renda.rds"
  )
  
  if (any(!file.exists(entradas))) {
    stop(
      "Arquivos ausentes:\n",
      paste(entradas[!file.exists(entradas)], collapse = "\n")
    )
  }
  
  dir.create(pasta_saida, recursive = TRUE, showWarnings = FALSE)
  dir.create(pasta_relatorios, recursive = TRUE, showWarnings = FALSE)
  
  conferir_colunas <- function(x, campos, nome) {
    faltantes <- setdiff(campos, names(x))
    if (length(faltantes) > 0L) {
      stop(
        nome, ": colunas ausentes: ",
        paste(faltantes, collapse = ", ")
      )
    }
  }
  
  conferir_contagens <- function(x) {
    if (
      !is.numeric(x) ||
      anyNA(x) ||
      any(!is.finite(x)) ||
      any(x < 0) ||
      any(x != floor(x))
    ) {
      stop("Contagens inválidas. Confira as etapas anteriores.")
    }
  }
  
  message("1/5 — Lendo contagens, população e contexto...")
  
  sinan <- as_tibble(readRDS(entradas[["sinan"]]))
  es <- as_tibble(readRDS(entradas[["es"]]))
  populacao <- as_tibble(readRDS(entradas[["populacao"]]))
  contexto <- as_tibble(readRDS(entradas[["contexto"]]))
  
  indicadores <- c(
    "renda_pc_media_2022",
    "taxa_analfabetismo",
    "pct_sem_coleta_lixo",
    "pct_sem_rede_agua",
    "pct_sem_rede_nem_septica"
  )
  
  conferir_colunas(
    sinan,
    c(
      "ano", "codigo_datasus_original",
      "casos_provaveis_operacional",
      "registros_classificacao_10_12"
    ),
    "SINAN"
  )
  
  conferir_colunas(
    es,
    c(
      "codigo_ibge", "ano", "referencia_temporal",
      "provaveis_operacional", "classificacao_10_12"
    ),
    "e-SUS VS"
  )
  
  conferir_colunas(
    populacao,
    c("codigo_ibge", "ano", "populacao"),
    "População"
  )
  
  conferir_colunas(
    contexto,
    c("codigo_ibge", "municipio_uf", indicadores),
    "Contexto"
  )
  
  sinan <- sinan |>
    filter(ano %in% 2022:2024) |>
    mutate(
      codigo_datasus_original =
        trimws(as.character(codigo_datasus_original))
    )
  
  conferir_contagens(sinan$casos_provaveis_operacional)
  conferir_contagens(sinan$registros_classificacao_10_12)
  
  stopifnot(
    all(
      sinan$registros_classificacao_10_12 <=
        sinan$casos_provaveis_operacional
    ),
    !anyDuplicated(
      sinan[c("ano", "codigo_datasus_original")]
    )
  )
  
  # 2. Correspondência municipal ------------------------------
  
  message("2/5 — Compatibilizando os códigos municipais...")
  
  populacao <- populacao |>
    transmute(
      codigo_ibge = as.character(codigo_ibge),
      ano = as.integer(ano),
      populacao = populacao
    ) |>
    filter(ano %in% 2022:2024)
  
  stopifnot(
    !anyNA(populacao$codigo_ibge),
    !anyDuplicated(populacao[c("codigo_ibge", "ano")]),
    all(grepl("^[0-9]{7}$", populacao$codigo_ibge))
  )
  
  chaves <- populacao |>
    distinct(codigo_ibge) |>
    mutate(
      codigo_datasus_original = substr(codigo_ibge, 1, 6)
    )
  
  stopifnot(!anyDuplicated(chaves$codigo_datasus_original))
  
  # Reutilizar SOMENTE os códigos do DF tratados anteriormente.
  # A compatibilização continua parcial.
  codigos_df <- c(
    "539902", "539903", "539904", "539905",
    "539906", "539907", "539908", "539909",
    "539910", "539912", "539914", "539915",
    "539916", "539918", "539919", "539920",
    "539921", "539924", "539926", "539927"
  )
  
  rastreio <- sinan |>
    left_join(
      chaves,
      by = "codigo_datasus_original",
      relationship = "many-to-one",
      na_matches = "never"
    ) |>
    mutate(
      agregado_df = codigo_datasus_original %in% codigos_df,
      
      codigo_ibge = if_else(
        agregado_df,
        "5300108",
        codigo_ibge
      ),
      
      situacao_codigo = case_when(
        agregado_df ~ "DF: agregação parcial já utilizada",
        !is.na(codigo_ibge) ~ "Correspondência direta",
        is.na(codigo_datasus_original) |
          codigo_datasus_original == "" ~ "Residência ausente",
        TRUE ~ "Código sem correspondência"
      )
    )
  
  pendencias_codigos <- rastreio |>
    filter(is.na(codigo_ibge))
  
  write_excel_csv2(
    pendencias_codigos,
    file.path(pasta_relatorios, "br_44_codigos_pendentes.csv")
  )
  
  sinan_municipal <- rastreio |>
    filter(!is.na(codigo_ibge)) |>
    group_by(codigo_ibge, ano) |>
    summarise(
      casos_sinan = sum(casos_provaveis_operacional),
      classificados_sinan = sum(registros_classificacao_10_12),
      .groups = "drop"
    )
  
  stopifnot(
    sum(sinan_municipal$casos_sinan) +
      sum(pendencias_codigos$casos_provaveis_operacional) ==
      sum(sinan$casos_provaveis_operacional)
  )
  
  # 3. Selecionar ES por ano da notificação --------------------
  
  es_notificacao <- es |>
    filter(
      referencia_temporal == "Notificação",
      ano %in% 2022:2024
    ) |>
    transmute(
      codigo_ibge = as.character(codigo_ibge),
      ano = as.integer(ano),
      casos_es = provaveis_operacional,
      classificados_es = classificacao_10_12
    )
  
  if (nrow(es_notificacao) == 0L) {
    stop("Não foram encontradas contagens do ES por notificação.")
  }
  
  conferir_contagens(es_notificacao$casos_es)
  conferir_contagens(es_notificacao$classificados_es)
  
  stopifnot(
    !anyDuplicated(es_notificacao[c("codigo_ibge", "ano")]),
    all(substr(es_notificacao$codigo_ibge, 1, 2) == "32"),
    all(
      es_notificacao$classificados_es <=
        es_notificacao$casos_es
    )
  )
  
  fora_populacao_es <- anti_join(
    es_notificacao,
    populacao,
    by = c("codigo_ibge", "ano")
  )
  
  if (nrow(fora_populacao_es) > 0L) {
    stop("Há códigos do ES sem correspondência na população.")
  }
  
  # 4. Montar uma linha por município e ano --------------------
  
  message("3/5 — Montando a base nacional com dois cenários...")
  
  contexto <- contexto |>
    transmute(
      codigo_ibge = as.character(codigo_ibge),
      municipio = municipio_uf,
      across(all_of(indicadores))
    )
  
  stopifnot(!anyDuplicated(contexto$codigo_ibge))
  
  base <- populacao |>
    left_join(
      contexto,
      by = "codigo_ibge",
      relationship = "many-to-one"
    ) |>
    left_join(
      sinan_municipal,
      by = c("codigo_ibge", "ano"),
      relationship = "one-to-one"
    ) |>
    left_join(
      es_notificacao,
      by = c("codigo_ibge", "ano"),
      relationship = "one-to-one"
    ) |>
    mutate(
      uf = substr(codigo_ibge, 1, 2),
      residente_es = uf == "32",
      
      populacao_valida =
        !is.na(populacao) &
        is.finite(populacao) &
        populacao > 0,
      
      contexto_completo = if_all(
        all_of(indicadores),
        ~ !is.na(.x) & is.finite(.x)
      ),
      
      tem_contagem_sinan = !is.na(casos_sinan),
      tem_contagem_es = !is.na(casos_es),
      
      # A: fonte nacional em todos os municípios.
      casos_a = casos_sinan,
      classificados_a = classificados_sinan,
      
      # B: substituição integral da fonte nos municípios do ES.
      # Não usa SINAN como preenchimento automático de ausências.
      casos_b = if_else(residente_es, casos_es, casos_sinan),
      classificados_b = if_else(
        residente_es,
        classificados_es,
        classificados_sinan
      ),
      
      fonte_a = "SINAN nacional",
      fonte_b = if_else(
        residente_es,
        "e-SUS VS estadual",
        "SINAN nacional"
      ),
      
      flag_df_parcial = codigo_ibge == "5300108",
      
      flag_territorio_mt = codigo_ibge %in% c(
        "5101837", "5106240", "5107925"
      ),
      
      # Mesmo município e denominador na comparação A versus B.
      # Isto NÃO certifica cobertura epidemiológica completa.
      suporte_comum =
        populacao_valida &
        !is.na(casos_a) &
        !is.na(casos_b),
      
      ano_contexto = 2022L,
      referencia_temporal = "Ano civil da notificação"
    )
  
  # Calcular taxas somente onde há numerador e população válida.
  base$taxa_a_100mil <- NA_real_
  base$taxa_b_100mil <- NA_real_
  
  valido_a <- base$populacao_valida & !is.na(base$casos_a)
  valido_b <- base$populacao_valida & !is.na(base$casos_b)
  
  base$taxa_a_100mil[valido_a] <-
    100000 * base$casos_a[valido_a] / base$populacao[valido_a]
  
  base$taxa_b_100mil[valido_b] <-
    100000 * base$casos_b[valido_b] / base$populacao[valido_b]
  
  base <- base |>
    mutate(
      diferenca_casos_b_menos_a = casos_b - casos_a,
      diferenca_taxa_b_menos_a = taxa_b_100mil - taxa_a_100mil
    )
  
  # Fora do ES, os dois cenários devem ser idênticos.
  fora_es <- !base$residente_es
  
  stopifnot(
    identical(base$casos_a[fora_es], base$casos_b[fora_es]),
    identical(
      base$classificados_a[fora_es],
      base$classificados_b[fora_es]
    ),
    nrow(base) == nrow(populacao),
    !anyDuplicated(base[c("codigo_ibge", "ano")])
  )
  
  # 5. Relatórios nacionais ----------------------------------
  
  message("4/5 — Conferindo cobertura e conservação das contagens...")
  
  cobertura <- base |>
    group_by(ano) |>
    summarise(
      linhas_municipais = n(),
      com_populacao = sum(populacao_valida),
      com_contagem_a = sum(!is.na(casos_a)),
      com_contagem_b = sum(!is.na(casos_b)),
      no_suporte_comum = sum(suporte_comum),
      sem_contexto_completo = sum(!contexto_completo),
      .groups = "drop"
    )
  
  # Totais restritos exatamente ao mesmo conjunto municipal.
  # Não são apresentados como totais completos do Brasil.
  comparacao_comum <- base |>
    filter(suporte_comum) |>
    group_by(ano) |>
    summarise(
      municipios_comparados = n(),
      populacao_comparada = sum(populacao),
      casos_a = sum(casos_a),
      casos_b = sum(casos_b),
      .groups = "drop"
    ) |>
    mutate(
      diferenca_casos = casos_b - casos_a,
      taxa_a_100mil = 100000 * casos_a / populacao_comparada,
      taxa_b_100mil = 100000 * casos_b / populacao_comparada,
      diferenca_taxa = taxa_b_100mil - taxa_a_100mil
    )
  
  resumo_codigos <- rastreio |>
    group_by(ano, situacao_codigo) |>
    summarise(
      casos = sum(casos_provaveis_operacional),
      .groups = "drop"
    )
  
  ausencias <- base |>
    filter(
      !populacao_valida |
        is.na(casos_a) |
        is.na(casos_b) |
        !contexto_completo
    ) |>
    select(
      codigo_ibge, municipio, ano, populacao,
      casos_a, casos_b, populacao_valida,
      contexto_completo, suporte_comum
    )
  
  comparacao_es <- base |>
    filter(residente_es) |>
    select(
      codigo_ibge, municipio, ano, populacao,
      casos_a, casos_b, classificados_a, classificados_b,
      taxa_a_100mil, taxa_b_100mil,
      diferenca_casos_b_menos_a,
      diferenca_taxa_b_menos_a,
      suporte_comum
    )
  
  # Conferir que os casos mapeados entraram na base.
  stopifnot(
    sum(base$casos_sinan, na.rm = TRUE) ==
      sum(sinan_municipal$casos_sinan),
    
    sum(base$casos_es, na.rm = TRUE) ==
      sum(es_notificacao$casos_es)
  )
  
  message("5/5 — Salvando e relendo a base nacional...")
  
  destino <- file.path(
    pasta_saida,
    "br_44_base_nacional_cenarios_2022_2024.rds"
  )
  
  objeto <- as.data.frame(base)
  
  saveRDS(
    objeto,
    destino,
    version = 2,
    compress = FALSE
  )
  
  if (!identical(objeto, readRDS(destino))) {
    stop("Falha na validação do RDS salvo.")
  }
  
  write_excel_csv2(
    base,
    file.path(
      pasta_saida,
      "br_44_base_nacional_cenarios_2022_2024.csv"
    )
  )
  
  relatorios <- list(
    br_44_cobertura_cenarios = cobertura,
    br_44_comparacao_nacional_suporte_comum = comparacao_comum,
    br_44_resumo_codigos = resumo_codigos,
    br_44_ausencias = ausencias,
    br_44_comparacao_municipios_es = comparacao_es
  )
  
  for (nome in names(relatorios)) {
    write_excel_csv2(
      relatorios[[nome]],
      file.path(pasta_relatorios, paste0(nome, ".csv"))
    )
  }
  
  writeLines(
    c(
      "ETAPA 44 — CENARIOS NACIONAIS DE FONTE",
      paste("Processamento:", Sys.Date()),
      "Período: 2022–2024; ano civil da notificação.",
      "A: SINAN em todos os municípios.",
      "B: e-SUS VS para residentes do ES; SINAN nos demais.",
      "As contagens das duas fontes não foram somadas.",
      "B é cenário de sensibilidade, não integração definitiva.",
      "B pode não representar moradores do ES notificados fora do estado.",
      "Ausência de linha de casos mantida como NA.",
      "Uma linha existente com zero casos mantém zero.",
      "Comparação A/B usa o mesmo conjunto municipal por ano.",
      "O conjunto comparado pode variar entre anos.",
      "Presença de registros não certifica cobertura completa.",
      "DF mantém a agregação parcial utilizada anteriormente.",
      "Mudanças territoriais de MT permanecem sinalizadas.",
      "Indicadores contextuais fixos de 2022.",
      "Taxas são brutas, não padronizadas por idade.",
      "Definições operacionais das etapas anteriores preservadas.",
      "Classificações 10–12 também mantidas separadamente.",
      "Nenhuma conclusão causal ou estratificação de risco nesta etapa.",
      "Arquivos anteriores preservados."
    ),
    file.path(pasta_saida, "br_44_notas_metodologicas.txt")
  )
  
  cat("\nCOBERTURA DA BASE NACIONAL\n")
  print(as_tibble(cobertura), n = Inf, width = Inf)
  
  cat("\nCOMPARAÇÃO NACIONAL — MESMOS MUNICÍPIOS EM A E B\n")
  print(as_tibble(comparacao_comum), n = Inf, width = Inf)
  
  cat("\nCORRESPONDÊNCIA DOS CÓDIGOS SINAN\n")
  print(as_tibble(resumo_codigos), n = Inf, width = Inf)
  
  message(
    "\nEtapa 44 concluída.",
    "\nBase nacional com dois cenários salva e relida.",
    "\nPróxima etapa: quintis nacionais e desigualdades por cenário."
  )
}

executar_etapa44()