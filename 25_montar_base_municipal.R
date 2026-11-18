# ============================================================
# 25 — Base municipal integrada de dengue, 2022–2025
#
# Uma linha por código IBGE e ano.
# Indicadores socioambientais fixos do Censo 2022.
# População anual da série MS.
# Ausência de registro de casos permanece NA.
# Taxas provisórias: registros disponíveis / população.
# ============================================================

library(tidyverse)

pasta_projeto <- path.expand("~/desigualdades_dengue")

if (!dir.exists(pasta_projeto)) {
  stop("Pasta do projeto não encontrada.")
}

setwd(pasta_projeto)

dir.create(
  "resultados/tabelas",
  recursive = TRUE,
  showWarnings = FALSE
)

# 1. Ler os arquivos ------------------------------------------

arquivos <- c(
  populacao = "dados_tratados/populacao_ms_2022_2025.rds",
  casos = paste0(
    "dados_tratados/",
    "dengue_populacao_2022_2025_df_parcial.rds"
  ),
  contexto = "dados_tratados/base_municipal_2022_com_renda.rds"
)

if (any(!file.exists(arquivos))) {
  stop(
    "Arquivos ausentes:\n",
    paste(arquivos[!file.exists(arquivos)], collapse = "\n")
  )
}

message("1/5 — Lendo população, casos e indicadores...")

pop_original <- readRDS(arquivos[["populacao"]])
casos_original <- readRDS(arquivos[["casos"]])
contexto_original <- readRDS(arquivos[["contexto"]])

indicadores <- c(
  "renda_pc_media_2022",
  "taxa_analfabetismo",
  "pct_sem_coleta_lixo",
  "pct_sem_rede_agua",
  "pct_sem_rede_nem_septica"
)

campos_contexto <- c("codigo_ibge", indicadores)

if (!all(campos_contexto %in% names(contexto_original))) {
  stop(
    "Indicadores ausentes na base de contexto: ",
    paste(
      setdiff(campos_contexto, names(contexto_original)),
      collapse = ", "
    )
  )
}

# 2. Preparar as três tabelas ----------------------------------

populacao <- pop_original |>
  transmute(
    codigo_ibge = as.character(codigo_ibge),
    codigo_datasus = as.character(codigo_datasus),
    municipio = municipio_fonte,
    ano = as.integer(ano),
    populacao
  )

contexto <- contexto_original |>
  select(all_of(campos_contexto)) |>
  mutate(
    codigo_ibge = as.character(codigo_ibge),
    ano_referencia_contexto = 2022L
  )

# Separar registros que ainda não podem ser ligados
# a uma unidade municipal da tabela populacional.
pendencias_residencia <- casos_original |>
  filter(is.na(codigo_ibge))

casos <- casos_original |>
  filter(!is.na(codigo_ibge)) |>
  transmute(
    codigo_ibge = as.character(codigo_ibge),
    ano = as.integer(ano),
    casos_provaveis_operacional,
    registros_classificacao_10_12,
    provaveis_codigo_8,
    provaveis_codigo_0,
    provaveis_classificacao_ausente,
    provaveis_agravo_ausente,
    casos_agregados_localidades_df,
    tem_linha_casos = TRUE
  )

stopifnot(
  !anyNA(populacao$codigo_ibge),
  !anyNA(populacao$ano),
  !anyDuplicated(populacao[c("codigo_ibge", "ano")]),
  !anyDuplicated(casos[c("codigo_ibge", "ano")]),
  !anyDuplicated(contexto$codigo_ibge),
  setequal(unique(populacao$ano), 2022:2025),
  all(vapply(contexto[indicadores], is.numeric, logical(1)))
)

casos_fora_populacao <- casos |>
  anti_join(
    populacao,
    by = c("codigo_ibge", "ano")
  )

if (nrow(casos_fora_populacao) > 0L) {
  stop("Existem casos com código IBGE/ano fora da população.")
}

# 3. Montar o painel a partir da população ----------------------

message("2/5 — Integrando uma linha por município e ano...")

base <- populacao |>
  left_join(
    casos,
    by = c("codigo_ibge", "ano"),
    relationship = "one-to-one"
  ) |>
  left_join(
    contexto,
    by = "codigo_ibge",
    relationship = "many-to-one"
  ) |>
  mutate(
    tem_linha_casos = coalesce(tem_linha_casos, FALSE),
    codigo_uf = str_sub(codigo_ibge, 1, 2),
    
    populacao_valida =
      !is.na(populacao) &
      is.finite(populacao) &
      populacao > 0,
    
    contexto_completo = if_all(
      all_of(indicadores),
      ~ !is.na(.x) & is.finite(.x)
    ),
    
    # Sinalizações independentes, sem excluir linhas.
    flag_cobertura_es = codigo_uf == "32",
    
    flag_df_parcial = codigo_ibge == "5300108",
    
    # Grupo territorial que ainda requer compatibilização.
    # Esta lista não representa uma auditoria de todas
    # as mudanças territoriais do Brasil.
    flag_grupo_territorial_mt = codigo_ibge %in% c(
      "5101837", # Boa Esperança do Norte
      "5106240", # Nova Ubiratã
      "5107925"  # Sorriso
    ),
    
    situacao_registro = case_when(
      !populacao_valida ~ "Sem denominador válido",
      !tem_linha_casos ~ "Sem linha de casos; zero não atribuído",
      TRUE ~ "Com linha de casos e denominador válido"
    )
  )

stopifnot(
  nrow(base) == nrow(populacao),
  !anyDuplicated(base[c("codigo_ibge", "ano")])
)

# 4. Calcular taxas provisórias dos registros disponíveis -------

message("3/5 — Calculando taxas provisórias e conferindo totais...")

# Inicializar como NA para não dividir por denominadores inválidos.
base$taxa_registrada_provisoria_100mil <- NA_real_
base$taxa_classificacao_10_12_100mil <- NA_real_

pode_calcular <- base$populacao_valida & base$tem_linha_casos

base$taxa_registrada_provisoria_100mil[pode_calcular] <-
  100000 *
  base$casos_provaveis_operacional[pode_calcular] /
  base$populacao[pode_calcular]

base$taxa_classificacao_10_12_100mil[pode_calcular] <-
  100000 *
  base$registros_classificacao_10_12[pode_calcular] /
  base$populacao[pode_calcular]

# A existência de uma taxa não certifica cobertura completa.
# Não criar um indicador de "apto à análise" baseado apenas
# na presença de registros.

antes <- casos |>
  group_by(ano) |>
  summarise(
    casos_antes = sum(casos_provaveis_operacional),
    .groups = "drop"
  )

depois <- base |>
  filter(tem_linha_casos) |>
  group_by(ano) |>
  summarise(
    casos_depois = sum(casos_provaveis_operacional),
    .groups = "drop"
  )

conferencia <- antes |>
  full_join(
    depois,
    by = "ano",
    relationship = "one-to-one"
  ) |>
  mutate(diferenca = casos_depois - casos_antes)

stopifnot(
  !anyNA(conferencia$diferenca),
  all(conferencia$diferenca == 0),
  all(
    is.na(base$casos_provaveis_operacional[!base$tem_linha_casos])
  ),
  all(
    is.na(
      base$taxa_registrada_provisoria_100mil[
        !base$tem_linha_casos | !base$populacao_valida
      ]
    )
  )
)

# 5. Relatórios ------------------------------------------------

message("4/5 — Preparando os relatórios...")

resumo <- base |>
  group_by(ano) |>
  summarise(
    linhas_municipais = n(),
    com_populacao_valida = sum(populacao_valida),
    com_linha_casos = sum(tem_linha_casos),
    com_populacao_sem_linha_casos = sum(
      populacao_valida & !tem_linha_casos
    ),
    sem_contexto_completo = sum(!contexto_completo),
    taxas_provisorias_calculadas = sum(
      !is.na(taxa_registrada_provisoria_100mil)
    ),
    .groups = "drop"
  )

ausencias_contexto <- base |>
  filter(!contexto_completo) |>
  select(
    codigo_ibge,
    municipio,
    ano,
    all_of(indicadores)
  )

sem_linha_casos <- base |>
  filter(populacao_valida, !tem_linha_casos) |>
  select(
    codigo_ibge,
    municipio,
    ano,
    populacao,
    flag_cobertura_es,
    flag_df_parcial,
    flag_grupo_territorial_mt
  )

sinalizacoes <- base |>
  group_by(ano) |>
  summarise(
    linhas_es = sum(flag_cobertura_es),
    linhas_df = sum(flag_df_parcial),
    linhas_grupo_mt = sum(flag_grupo_territorial_mt),
    .groups = "drop"
  )

# 6. Salvar ----------------------------------------------------

message("5/5 — Salvando a base municipal integrada...")

saveRDS(
  base,
  "dados_tratados/base_municipal_2022_2025_provisoria.rds"
)

write_excel_csv2(
  base,
  "dados_tratados/base_municipal_2022_2025_provisoria.csv"
)

relatorios <- list(
  base_municipal_resumo = resumo,
  base_municipal_ausencias_contexto = ausencias_contexto,
  base_municipal_sem_linha_casos = sem_linha_casos,
  base_municipal_sinalizacoes = sinalizacoes,
  base_municipal_conferencia_contagens = conferencia,
  base_municipal_pendencias_residencia = pendencias_residencia
)

iwalk(relatorios, function(tabela, nome) {
  write_excel_csv2(
    tabela,
    file.path("resultados/tabelas", paste0(nome, ".csv"))
  )
})

writeLines(
  c(
    "BASE MUNICIPAL PROVISÓRIA — 2022–2025",
    "",
    "Unidade: código IBGE e ano epidemiológico.",
    "População: série anual do Ministério da Saúde, etapa 12.",
    "Contexto: indicadores municipais fixos do Censo 2022.",
    "Indicadores de 2022 não representam medições anuais.",
    "",
    "Ausência de linha de casos mantida como NA, não zero.",
    "Taxa provisória: registros disponíveis / população * 100000.",
    "Taxa calculada não significa cobertura completa.",
    "Não estimar desigualdades apenas entre municípios com casos.",
    "",
    "Pendências:",
    "- Distrito Federal: agregação ainda parcial.",
    "- Espírito Santo: cobertura do e-SUS VS a verificar/complementar.",
    "- Boa Esperança do Norte, Nova Ubiratã e Sorriso:",
    "  compatibilização territorial pendente.",
    "- Outras diferenças territoriais ainda podem existir.",
    "- Códigos de residência não vinculados mantidos em relatório.",
    "- Tratamento dos municípios sem linha de casos ainda pendente.",
    "",
    "Fonte da limitação de cobertura do Espírito Santo:",
    "https://dadosabertos.saude.gov.br/dataset/arboviroses-dengue"
  ),
  "dados_tratados/base_municipal_provisoria_notas.txt"
)

cat("\nRESUMO DA BASE MUNICIPAL\n")
print(resumo, n = Inf, width = Inf)

cat("\nAUSÊNCIAS NOS INDICADORES SOCIOAMBIENTAIS\n")
print(ausencias_contexto, n = 20, width = Inf)

cat("\nCONFERÊNCIA DAS CONTAGENS INTEGRADAS\n")
print(conferencia, n = Inf, width = Inf)

message(
  "Etapa 25 concluída. Base municipal integrada e salva ",
  "com taxas provisórias e sinalizações de qualidade."
)