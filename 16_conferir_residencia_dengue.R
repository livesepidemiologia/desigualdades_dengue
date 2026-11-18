# ============================================================
# 16 — Conferir residência e classificação dos registros
# ============================================================
# Usa apenas arquivos já salvos.
# Não calcula incidência e não exclui registros.
# ============================================================

library(tidyverse)

# 1. Conferir os arquivos

arquivo_dengue <- paste0(
  "dados_tratados/",
  "dengue_2022_campos_selecionados.rds"
)

arquivo_pop <- paste0(
  "dados_tratados/",
  "populacao_ms_2022_2025.rds"
)

if (!all(file.exists(c(arquivo_dengue, arquivo_pop)))) {
  stop("Confira os arquivos salvos nas etapas 12 e 15.")
}

pasta <- "resultados/tabelas"

dir.create(
  pasta,
  recursive = TRUE,
  showWarnings = FALSE
)

message("1/4 — Lendo os arquivos...")

dengue <- readRDS(arquivo_dengue)
populacao <- readRDS(arquivo_pop)

stopifnot(
  all(
    c("ID_AGRAVO", "CLASSI_FIN", "ID_MN_RESI") %in%
      names(dengue)
  ),
  all(
    c("codigo_ibge", "ano", "populacao") %in%
      names(populacao)
  )
)

# 2. Cruzar agravo e classificação final
# Preservar códigos originais, inclusive zero e ausências.

message("2/4 — Cruzando agravo e classificação...")

cruzamento <- dengue |>
  transmute(
    agravo = na_if(str_trim(ID_AGRAVO), ""),
    classificacao_final = na_if(str_trim(CLASSI_FIN), "")
  ) |>
  count(
    agravo,
    classificacao_final,
    name = "registros",
    sort = TRUE
  )

stopifnot(
  sum(cruzamento$registros) == nrow(dengue)
)

# 3. Conferir os municípios de residência
# Resumir antes de relacionar com a população.

message("3/4 — Conferindo municípios de residência...")

chaves <- populacao |>
  filter(ano == 2022) |>
  transmute(
    codigo_ibge = as.character(codigo_ibge),
    codigo_datasus = str_sub(codigo_ibge, 1, 6),
    populacao_2022 = populacao
  )

stopifnot(
  nrow(chaves) > 0L,
  !anyNA(chaves$codigo_ibge),
  all(str_detect(chaves$codigo_ibge, "^[0-9]{7}$")),
  !anyDuplicated(chaves$codigo_datasus)
)

residencia <- dengue |>
  transmute(
    codigo_datasus = na_if(str_trim(ID_MN_RESI), "")
  ) |>
  count(codigo_datasus, name = "registros") |>
  left_join(
    chaves,
    by = "codigo_datasus",
    relationship = "many-to-one",
    na_matches = "never"
  ) |>
  mutate(
    situacao = case_when(
      is.na(codigo_datasus) ~
        "Código de residência ausente",
      
      !str_detect(codigo_datasus, "^[0-9]{6}$") ~
        "Formato inesperado",
      
      is.na(codigo_ibge) ~
        "Código não encontrado na população",
      
      is.na(populacao_2022) |
        !is.finite(populacao_2022) |
        populacao_2022 <= 0 ~
        "Município sem denominador válido em 2022",
      
      TRUE ~
        "Correspondência com denominador disponível"
    ),
    
    # Derivada do código municipal de residência.
    # Não presumir que SG_UF represente residência.
    uf_codigo_residencia = if_else(
      !is.na(codigo_ibge),
      str_sub(codigo_ibge, 1, 2),
      NA_character_
    )
  )

stopifnot(
  sum(residencia$registros) == nrow(dengue)
)

resumo_residencia <- residencia |>
  group_by(situacao) |>
  summarise(
    registros = sum(registros),
    .groups = "drop"
  ) |>
  mutate(
    percentual = round(
      100 * registros / sum(registros),
      4
    )
  )

pendencias_residencia <- residencia |>
  filter(
    situacao !=
      "Correspondência com denominador disponível"
  )

registros_por_uf <- residencia |>
  filter(!is.na(codigo_ibge)) |>
  group_by(uf_codigo_residencia) |>
  summarise(
    municipios_com_registro = n_distinct(codigo_ibge),
    registros = sum(registros),
    .groups = "drop"
  ) |>
  mutate(
    observacao = if_else(
      uf_codigo_residencia == "32",
      "ES: conferir cobertura do e-SUS VS",
      ""
    )
  )

# Município sem registro nesta extração não significa
# automaticamente município sem casos.

municipios_sem_registro <- chaves |>
  filter(
    !is.na(populacao_2022),
    is.finite(populacao_2022),
    populacao_2022 > 0
  ) |>
  anti_join(
    residencia |>
      filter(!is.na(codigo_ibge)) |>
      distinct(codigo_ibge),
    by = "codigo_ibge"
  )

# 4. Salvar os relatórios

message("4/4 — Salvando as conferências...")

relatorios <- list(
  dengue_2022_agravo_classificacao = cruzamento,
  dengue_2022_correspondencia_residencia = residencia,
  dengue_2022_resumo_residencia = resumo_residencia,
  dengue_2022_pendencias_residencia = pendencias_residencia,
  dengue_2022_registros_por_uf_residencia = registros_por_uf,
  dengue_2022_municipios_sem_registro = municipios_sem_registro
)

iwalk(
  relatorios,
  function(tabela, nome) {
    write_excel_csv2(
      tabela,
      file.path(pasta, paste0(nome, ".csv"))
    )
  }
)

# 5. Mostrar os resultados

cat("\nAGRAVO × CLASSIFICAÇÃO FINAL\n")
print(cruzamento, n = Inf, width = Inf)

cat("\nCORRESPONDÊNCIA DOS MUNICÍPIOS\n")
print(resumo_residencia, n = Inf, width = Inf)

cat("\nPENDÊNCIAS DE RESIDÊNCIA\n")
print(pendencias_residencia, n = 50, width = Inf)

cat("\nREGISTROS POR UF DE RESIDÊNCIA\n")
print(registros_por_uf, n = Inf, width = Inf)

cat(
  "\nMunicípios com população válida, mas sem registro",
  "neste arquivo:",
  nrow(municipios_sem_registro),
  "\n"
)

message(
  "Conferência concluída. ",
  "Nenhum registro foi excluído e nenhuma incidência calculada."
)