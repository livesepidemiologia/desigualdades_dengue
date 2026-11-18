# ============================================================
# 24a — Corrigir a decomposição das contagens do DF
#
# Usa o rastreio salvo na etapa 24.
# Calcula contribuições antes de agrupar.
# Confere todas as contagens e reconstrói a integração.
# ============================================================

library(tidyverse)

pasta_projeto <- path.expand("~/desigualdades_dengue")

if (!dir.exists(pasta_projeto)) {
  stop("Pasta do projeto não encontrada.")
}

setwd(pasta_projeto)

arquivo_rastreio <- paste0(
  "dados_tratados/",
  "dengue_2022_2025_rastreio_codigos_df.rds"
)

arquivo_pop <- "dados_tratados/populacao_ms_2022_2025.rds"

if (!file.exists(arquivo_rastreio) || !file.exists(arquivo_pop)) {
  stop("Confira os arquivos das etapas 12 e 24.")
}

dir.create(
  "resultados/tabelas",
  recursive = TRUE,
  showWarnings = FALSE
)

# 1. Ler e validar --------------------------------------------

message("1/4 — Lendo o rastreio preservado...")

rastreio <- readRDS(arquivo_rastreio)
pop_original <- readRDS(arquivo_pop)

medidas <- c(
  "registros_no_periodo",
  "casos_provaveis_operacional",
  "registros_classificacao_10_12",
  "provaveis_codigo_8",
  "provaveis_codigo_0",
  "provaveis_classificacao_ausente",
  "provaveis_agravo_ausente"
)

stopifnot(
  all(
    c(
      "ano", "codigo_original", "codigo_datasus",
      "recodificado_df", medidas
    ) %in% names(rastreio)
  ),
  !anyNA(rastreio$recodificado_df),
  !anyNA(rastreio[medidas]),
  !anyDuplicated(rastreio[c("ano", "codigo_original")])
)

populacao <- pop_original |>
  transmute(
    ano = as.integer(ano),
    codigo_datasus = str_trim(as.character(codigo_datasus)),
    codigo_ibge = as.character(codigo_ibge),
    municipio_fonte,
    populacao,
    presente_na_populacao = TRUE
  )

stopifnot(
  !anyNA(populacao$codigo_datasus),
  !anyDuplicated(populacao[c("ano", "codigo_datasus")])
)

# 2. Calcular as contribuições ANTES de agrupar -----------------

message("2/4 — Recalculando as contribuições por código...")

contribuicoes <- rastreio |>
  mutate(
    contribuicao_recodificada = if_else(
      recodificado_df,
      as.double(casos_provaveis_operacional),
      0
    ),
    contribuicao_codigo_direto = if_else(
      !recodificado_df,
      as.double(casos_provaveis_operacional),
      0
    )
  )

contagens <- contribuicoes |>
  group_by(ano, codigo_datasus) |>
  summarise(
    across(all_of(medidas), sum),
    
    casos_agregados_localidades_df = sum(
      contribuicao_recodificada
    ),
    
    casos_codigo_direto = sum(
      contribuicao_codigo_direto
    ),
    
    .groups = "drop"
  )

stopifnot(
  !anyNA(contagens$casos_agregados_localidades_df),
  !anyNA(contagens$casos_codigo_direto),
  
  all(
    contagens$casos_provaveis_operacional ==
      contagens$casos_codigo_direto +
      contagens$casos_agregados_localidades_df
  ),
  
  !anyDuplicated(contagens[c("ano", "codigo_datasus")])
)

# Conferir a conservação de todas as medidas por ano.
antes <- rastreio |>
  group_by(ano) |>
  summarise(
    across(all_of(medidas), sum),
    .groups = "drop"
  ) |>
  pivot_longer(
    all_of(medidas),
    names_to = "medida",
    values_to = "antes"
  )

depois <- contagens |>
  group_by(ano) |>
  summarise(
    across(all_of(medidas), sum),
    .groups = "drop"
  ) |>
  pivot_longer(
    all_of(medidas),
    names_to = "medida",
    values_to = "depois"
  )

conferencia <- antes |>
  left_join(
    depois,
    by = c("ano", "medida"),
    relationship = "one-to-one"
  ) |>
  mutate(diferenca = depois - antes)

stopifnot(
  !anyNA(conferencia$diferenca),
  all(conferencia$diferenca == 0)
)

# 3. Reconstruir a integração ----------------------------------

message("3/4 — Associando os denominadores e conferindo o DF...")

integracao <- contagens |>
  left_join(
    populacao,
    by = c("ano", "codigo_datasus"),
    relationship = "one-to-one",
    na_matches = "never"
  ) |>
  mutate(
    situacao = case_when(
      is.na(codigo_datasus) ~
        "Código de residência ausente",
      
      is.na(presente_na_populacao) ~
        "Código ainda sem correspondência",
      
      is.na(populacao) |
        !is.finite(populacao) |
        populacao <= 0 ~
        "Sem população válida",
      
      TRUE ~ "Correspondência com população válida"
    )
  )

stopifnot(nrow(integracao) == nrow(contagens))

resumo_df <- integracao |>
  filter(codigo_datasus == "530010") |>
  transmute(
    ano,
    codigo_ibge,
    casos_codigo_direto,
    casos_agregados_localidades_df,
    casos_df_apos_agregacao_parcial =
      casos_provaveis_operacional,
    populacao
  ) |>
  arrange(ano)

stopifnot(
  nrow(resumo_df) == 4L,
  setequal(resumo_df$ano, 2022:2025),
  !anyNA(resumo_df),
  all(resumo_df$codigo_ibge == "5300108"),
  all(
    resumo_df$casos_df_apos_agregacao_parcial ==
      resumo_df$casos_codigo_direto +
      resumo_df$casos_agregados_localidades_df
  )
)

# Checagem independente: comparar os casos diretos do DF
# com as linhas de código original 530010.
diretos_origem <- rastreio |>
  filter(codigo_original == "530010") |>
  group_by(ano) |>
  summarise(
    direto_na_origem = sum(casos_provaveis_operacional),
    .groups = "drop"
  )

checagem_df <- resumo_df |>
  left_join(
    diretos_origem,
    by = "ano",
    relationship = "one-to-one"
  )

stopifnot(
  !anyNA(checagem_df$direto_na_origem),
  all(
    checagem_df$casos_codigo_direto ==
      checagem_df$direto_na_origem
  )
)

resumo <- integracao |>
  group_by(ano, situacao) |>
  summarise(
    linhas = n(),
    casos = sum(casos_provaveis_operacional),
    .groups = "drop"
  )

pendencias <- integracao |>
  filter(situacao != "Correspondência com população válida") |>
  select(
    ano,
    codigo_datasus,
    casos_provaveis_operacional,
    situacao
  ) |>
  arrange(ano, codigo_datasus)

# 4. Salvar os resultados corrigidos ---------------------------

message("4/4 — Salvando a base e os relatórios corrigidos...")

saveRDS(
  integracao,
  "dados_tratados/dengue_populacao_2022_2025_df_parcial.rds"
)

relatorios <- list(
  df_resumo_agregacao_parcial = resumo_df,
  df_validacao_contagem_direta = checagem_df,
  dengue_populacao_resumo_apos_df = resumo,
  dengue_populacao_pendencias_apos_df = pendencias,
  dengue_populacao_conservacao_contagens_df = conferencia
)

iwalk(relatorios, function(tabela, nome) {
  write_excel_csv2(
    tabela,
    file.path("resultados/tabelas", paste0(nome, ".csv"))
  )
})

cat("\nAGREGAÇÃO PARCIAL DO DF — CORRIGIDA\n")
print(resumo_df, n = Inf, width = Inf)

cat("\nCORRESPONDÊNCIA COM A POPULAÇÃO\n")
print(resumo, n = Inf, width = Inf)

cat("\nCONFERÊNCIA DE TODAS AS CONTAGENS\n")
cat("Maior diferença absoluta:", max(abs(conferencia$diferenca)), "\n")

message(
  "Correção concluída. Decomposição do DF validada; ",
  "códigos não documentados continuam pendentes."
)