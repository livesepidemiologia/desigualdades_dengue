# ============================================================
# 89 — Exporta a base municipal agregada para o repositório
# Brasil, 2022–2025 | Cenário A | regra atual do numerador
#
# Gera, em dados_publicos/:
#   base_municipal_dengue_2022_2025.csv  (painel município-ano)
#   indicadores_socioambientais_2022.csv (um registro por município)
#   dicionario_de_dados.csv
#
# Só dados agregados por município (sem microdados do SINAN).
# Mesma base das etapas 56, 59, 60 e 82 a 88.
# Não altera as bases anteriores.
# ============================================================

executar_etapa89 <- function() {

  suppressPackageStartupMessages({
    library(dplyr)
    library(tidyr)
  })

  pasta <- "dados_tratados/integracao_nacional"
  destino <- "dados_publicos"

  arquivos <- c(
    etapa59 = file.path(pasta, "br_59_sensibilidade_municipios_sem_registros.rds"),
    etapa56 = file.path(pasta, "br_56_estratificadores_referencia_2022.rds")
  )

  if (any(!file.exists(arquivos))) {
    stop("Arquivos não encontrados:\n",
         paste(arquivos[!file.exists(arquivos)], collapse = "\n"))
  }

  message("1/3 — Montando o painel município-ano...")

  etapa59 <- readRDS(arquivos[["etapa59"]])
  etapa56 <- readRDS(arquivos[["etapa56"]])

  painel <- etapa59$base |>
    filter(elegivel_sensibilidade_59 %in% TRUE) |>
    transmute(
      codigo_ibge = as.character(codigo_ibge),
      ano,
      populacao,
      casos_cenario_A = as.numeric(casos_fonte_sensibilidade_59),
      casos_classificacao_10a12 = as.numeric(classificados_a),
      contagem_zero_atribuida = zero_registros_atribuido_59,
      municipio_es = residente_es_59,
      df_cobertura_parcial = flag_df_parcial,
      mt_sinalizado = flag_territorio_mt
    ) |>
    arrange(codigo_ibge, ano)

  if (nrow(painel) != 22280 || anyDuplicated(painel[c("codigo_ibge", "ano")])) {
    stop("O painel deveria ter 22.280 linhas únicas (5.570 municípios x 4 anos).")
  }

  message("2/3 — Indicadores socioambientais de 2022...")

  indicadores <- etapa56$atribuicao_municipal |>
    transmute(codigo_ibge = as.character(codigo_ibge),
              estratificador, valor_2022, quintil) |>
    filter(codigo_ibge %in% painel$codigo_ibge) |>
    mutate(nome = case_when(
      estratificador == "Renda" ~ "renda",
      estratificador == "Escolaridade" ~ "escolaridade",
      estratificador == "Privação de água" ~ "privacao_agua",
      estratificador == "Privação de esgotamento" ~ "privacao_esgoto",
      estratificador == "Privação de coleta de lixo" ~ "privacao_lixo",
      estratificador == "Densidade demográfica" ~ "densidade",
      TRUE ~ estratificador
    )) |>
    select(codigo_ibge, nome, valor_2022, quintil) |>
    pivot_wider(names_from = nome, values_from = c(valor_2022, quintil),
                names_glue = "{nome}_{.value}")

  message("3/3 — Salvando...")

  dir.create(destino, showWarnings = FALSE)

  write.csv(painel, file.path(destino, "base_municipal_dengue_2022_2025.csv"),
            row.names = FALSE, na = "", fileEncoding = "UTF-8")
  write.csv(indicadores, file.path(destino, "indicadores_socioambientais_2022.csv"),
            row.names = FALSE, na = "", fileEncoding = "UTF-8")

  dicionario <- tibble::tribble(
    ~arquivo, ~variavel, ~descricao,
    "base_municipal", "codigo_ibge", "Código do município (IBGE)",
    "base_municipal", "ano", "Ano da notificação (2022 a 2025)",
    "base_municipal", "populacao", "Estimativa populacional (RIPSA/CGIAE/SVSA)",
    "base_municipal", "casos_cenario_A", "Casos de dengue, regra da análise principal (cenário A), por município de residência",
    "base_municipal", "casos_classificacao_10a12", "Casos com classificação final 10 a 12 do SINAN (análise de sensibilidade S1)",
    "base_municipal", "contagem_zero_atribuida", "TRUE se o município não teve registros e recebeu contagem zero",
    "base_municipal", "municipio_es", "TRUE para municípios do Espírito Santo (fonte estadual)",
    "base_municipal", "df_cobertura_parcial", "TRUE para o Distrito Federal com cobertura parcial",
    "base_municipal", "mt_sinalizado", "TRUE para municípios de Mato Grosso sinalizados na conferência territorial",
    "indicadores", "*_valor_2022", "Valor do indicador no Censo 2022 (renda per capita; % sem instrução ou fundamental incompleto; % domicílios sem água por rede, sem esgoto adequado, sem coleta de lixo; hab./km²)",
    "indicadores", "*_quintil", "Quintil do indicador, como gerado na etapa 56 (ver orientação G1 a G5 nos scripts 82 a 88)"
  )
  write.csv(dicionario, file.path(destino, "dicionario_de_dados.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")

  message("\nEtapa 89 concluída.",
          "\nArquivos em: ", destino,
          "\nLinhas do painel: ", nrow(painel),
          " | Municípios com indicadores: ", nrow(indicadores))

  invisible(list(painel = painel, indicadores = indicadores))
}

resultados89 <- executar_etapa89()
