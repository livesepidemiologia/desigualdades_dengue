# ============================================================
# 23 — Integrar contagens de dengue à população, 2022–2025
#
# Correspondência exata por código DATASUS e ano.
# Preserva códigos sem correspondência para resolução.
# Não transforma ausência de registro em zero.
# Não calcula incidência nesta etapa.
# ============================================================

library(tidyverse)

# 1. Conferir os arquivos --------------------------------------

pasta_projeto <- path.expand("~/desigualdades_dengue")

if (!dir.exists(pasta_projeto)) {
  stop("Pasta do projeto não encontrada.")
}

setwd(pasta_projeto)

arquivo_casos <- paste0(
  "dados_tratados/",
  "dengue_2022_2025_contagem_residencia_original.rds"
)

arquivo_populacao <- paste0(
  "dados_tratados/",
  "populacao_ms_2022_2025.rds"
)

if (!file.exists(arquivo_casos)) {
  stop("Execute primeiro a etapa 22.")
}

if (!file.exists(arquivo_populacao)) {
  stop("População não encontrada. Confira a etapa 12.")
}

dir.create(
  "resultados/tabelas",
  recursive = TRUE,
  showWarnings = FALSE
)

message("1/4 — Lendo as contagens e a população...")

casos <- readRDS(arquivo_casos)
populacao_original <- readRDS(arquivo_populacao)

campos_casos <- c(
  "ano",
  "codigo_datasus",
  "casos_provaveis_operacional",
  "registros_classificacao_10_12"
)

campos_populacao <- c(
  "ano",
  "codigo_datasus",
  "codigo_ibge",
  "municipio_fonte",
  "populacao"
)

if (!all(campos_casos %in% names(casos))) {
  stop("A tabela de casos não possui todos os campos esperados.")
}

if (!all(campos_populacao %in% names(populacao_original))) {
  stop("A população não possui todos os campos esperados.")
}

# 2. Preparar e validar as chaves -------------------------------

casos <- casos |>
  mutate(
    ano = as.integer(ano),
    codigo_datasus = na_if(
      str_trim(as.character(codigo_datasus)),
      ""
    )
  )

populacao <- populacao_original |>
  transmute(
    ano = as.integer(ano),
    codigo_datasus = str_trim(as.character(codigo_datasus)),
    codigo_ibge = str_trim(as.character(codigo_ibge)),
    municipio_fonte,
    populacao,
    registro_populacional_presente = TRUE
  )

stopifnot(
  !anyNA(casos$ano),
  !anyNA(populacao$ano),
  setequal(unique(casos$ano), 2022:2025),
  setequal(unique(populacao$ano), 2022:2025),
  
  !anyNA(populacao$codigo_datasus),
  !anyNA(populacao$codigo_ibge),
  
  all(str_detect(populacao$codigo_datasus, "^[0-9]{6}$")),
  all(str_detect(populacao$codigo_ibge, "^[0-9]{7}$")),
  
  all(
    populacao$codigo_datasus ==
      str_sub(populacao$codigo_ibge, 1, 6)
  ),
  
  !anyDuplicated(casos[c("codigo_datasus", "ano")]),
  !anyDuplicated(populacao[c("codigo_datasus", "ano")]),
  
  is.numeric(populacao$populacao),
  !anyNA(casos$casos_provaveis_operacional),
  all(casos$casos_provaveis_operacional >= 0)
)

# 3. Cruzar por código e ano -----------------------------------

message("2/4 — Relacionando casos e população...")

integracao <- casos |>
  left_join(
    populacao,
    by = c("codigo_datasus", "ano"),
    relationship = "one-to-one",
    na_matches = "never"
  ) |>
  mutate(
    denominador_valido =
      !is.na(populacao) &
      is.finite(populacao) &
      populacao > 0,
    
    situacao = case_when(
      is.na(codigo_datasus) ~
        "Código de residência ausente",
      
      !str_detect(codigo_datasus, "^[0-9]{6}$") ~
        "Formato de código inválido",
      
      is.na(registro_populacional_presente) ~
        "Código não encontrado na população do ano",
      
      !denominador_valido ~
        "Código encontrado, mas sem população válida",
      
      TRUE ~
        "Correspondência exata com população válida"
    ),
    
    # Prefixo é apenas um recurso para conferir pendências.
    # Não é utilizado para atribuir um município.
    prefixo_codigo = if_else(
      !is.na(codigo_datasus) &
        str_detect(codigo_datasus, "^[0-9]{6}$"),
      str_sub(codigo_datasus, 1, 2),
      NA_character_
    ),
    
    correspondencia_valida =
      situacao == "Correspondência exata com população válida"
  )

stopifnot(nrow(integracao) == nrow(casos))

# Conferir se o cruzamento preservou as contagens por ano.
conferencia_totais <- casos |>
  group_by(ano) |>
  summarise(
    total_antes = sum(casos_provaveis_operacional),
    .groups = "drop"
  ) |>
  left_join(
    integracao |>
      group_by(ano) |>
      summarise(
        total_depois = sum(casos_provaveis_operacional),
        .groups = "drop"
      ),
    by = "ano",
    relationship = "one-to-one"
  ) |>
  mutate(diferenca = total_depois - total_antes)

stopifnot(all(conferencia_totais$diferenca == 0))

# 4. Organizar os relatórios -----------------------------------

message("3/4 — Organizando correspondências e pendências...")

resumo <- integracao |>
  group_by(ano, situacao) |>
  summarise(
    linhas = n(),
    casos = sum(casos_provaveis_operacional),
    .groups = "drop"
  ) |>
  group_by(ano) |>
  mutate(
    percentual_casos = round(
      100 * casos / sum(casos),
      4
    )
  ) |>
  ungroup()

pendencias <- integracao |>
  filter(!correspondencia_valida) |>
  select(
    ano,
    codigo_datasus,
    prefixo_codigo,
    codigo_ibge,
    municipio_fonte,
    populacao,
    casos_provaveis_operacional,
    registros_classificacao_10_12,
    situacao
  ) |>
  arrange(ano, desc(casos_provaveis_operacional))

# Uma linha por código pendente, com as contagens dos quatro anos.
pendencias_por_codigo <- pendencias |>
  mutate(
    codigo_exibicao = coalesce(codigo_datasus, "AUSENTE")
  ) |>
  group_by(codigo_exibicao, ano) |>
  summarise(
    casos = sum(casos_provaveis_operacional),
    .groups = "drop"
  ) |>
  pivot_wider(
    names_from = ano,
    values_from = casos,
    names_prefix = "casos_"
  )

# Aqui, NA significa que o código não apareceu como pendência
# naquele ano. Não preencher esses valores automaticamente.

conferencia_df <- integracao |>
  filter(prefixo_codigo == "53") |>
  select(
    ano,
    codigo_datasus,
    codigo_ibge,
    municipio_fonte,
    casos_provaveis_operacional,
    situacao
  ) |>
  arrange(ano, codigo_datasus)

# Municípios com denominador válido sem linha correspondente
# nas contagens. Isso não estabelece ausência de transmissão.
municipios_sem_linha <- populacao |>
  filter(
    !is.na(populacao),
    is.finite(populacao),
    populacao > 0
  ) |>
  anti_join(
    casos,
    by = c("codigo_datasus", "ano"),
    na_matches = "never"
  ) |>
  mutate(
    observacao = paste(
      "Sem linha correspondente nas contagens da etapa 22;",
      "não convertido em zero."
    )
  )

resumo_sem_linha <- municipios_sem_linha |>
  count(ano, name = "municipios_sem_linha")

# 5. Salvar ----------------------------------------------------

message("4/4 — Salvando a integração e os relatórios...")

saveRDS(
  integracao,
  paste0(
    "dados_tratados/",
    "dengue_populacao_2022_2025_em_conferencia.rds"
  )
)

write_excel_csv2(
  integracao,
  paste0(
    "dados_tratados/",
    "dengue_populacao_2022_2025_em_conferencia.csv"
  )
)

relatorios <- list(
  dengue_populacao_resumo_correspondencia = resumo,
  dengue_populacao_pendencias = pendencias,
  dengue_populacao_pendencias_por_codigo = pendencias_por_codigo,
  dengue_populacao_conferencia_df = conferencia_df,
  dengue_populacao_municipios_sem_linha = municipios_sem_linha,
  dengue_populacao_conferencia_totais = conferencia_totais
)

iwalk(
  relatorios,
  function(tabela, nome) {
    write_excel_csv2(
      tabela,
      file.path(
        "resultados/tabelas",
        paste0(nome, ".csv")
      )
    )
  }
)

# 6. Mostrar resultados ----------------------------------------

cat("\nCORRESPONDÊNCIA ENTRE CASOS E POPULAÇÃO\n")
print(resumo, n = Inf, width = Inf)

cat("\nCÓDIGOS PENDENTES NOS QUATRO ANOS\n")
print(pendencias_por_codigo, n = Inf, width = Inf)

cat("\nMUNICÍPIOS COM POPULAÇÃO, MAS SEM LINHA NAS CONTAGENS\n")
print(resumo_sem_linha, n = Inf, width = Inf)

cat("\nCONFERÊNCIA DOS TOTAIS\n")
print(conferencia_totais, n = Inf, width = Inf)

message(
  "Etapa 23 concluída. Correspondências exatas integradas; ",
  "pendências preservadas. Nenhuma incidência calculada."
)
