# ============================================================
# 26 — Recorte provisório e quintis de renda
#
# Não seleciona municípios pela presença de casos.
# Não transforma ausência de registros em zero.
# Quintis de renda definidos entre municípios do recorte.
# Limites fixos de 2022, aplicados a todos os anos.
# ============================================================

library(tidyverse)

pasta_projeto <- path.expand("~/desigualdades_dengue")

if (!dir.exists(pasta_projeto)) {
  stop("Pasta do projeto não encontrada.")
}

setwd(pasta_projeto)

arquivo <- paste0(
  "dados_tratados/",
  "base_municipal_2022_2025_provisoria.rds"
)

if (!file.exists(arquivo)) {
  stop("Execute primeiro a etapa 25.")
}

dir.create(
  "resultados/tabelas",
  recursive = TRUE,
  showWarnings = FALSE
)

message("1/4 — Lendo a base municipal...")

base <- readRDS(arquivo)

campos <- c(
  "codigo_ibge", "municipio", "ano",
  "populacao_valida", "contexto_completo",
  "renda_pc_media_2022",
  "flag_cobertura_es", "flag_df_parcial",
  "flag_grupo_territorial_mt", "tem_linha_casos",
  "casos_provaveis_operacional", "populacao"
)

if (!all(campos %in% names(base))) {
  stop("A base não contém todos os campos esperados.")
}

stopifnot(
  !anyNA(base$codigo_ibge),
  !anyNA(base$ano),
  !anyDuplicated(base[c("codigo_ibge", "ano")]),
  setequal(unique(base$ano), 2022:2025)
)

# 1. Avaliar elegibilidade por município -----------------------
# A presença de casos NÃO é critério de seleção.

message("2/4 — Definindo o recorte provisório...")

elegibilidade <- base |>
  group_by(codigo_ibge) |>
  summarise(
    municipio = first(municipio),
    
    quatro_anos = setequal(ano, 2022:2025),
    
    populacao_valida_todos_anos =
      all(populacao_valida %in% TRUE),
    
    contexto_completo_todos_anos =
      all(contexto_completo %in% TRUE),
    
    pendencia_es = any(flag_cobertura_es %in% TRUE),
    pendencia_df = any(flag_df_parcial %in% TRUE),
    pendencia_territorial_mt =
      any(flag_grupo_territorial_mt %in% TRUE),
    
    .groups = "drop"
  ) |>
  mutate(
    incluir_recorte =
      quatro_anos &
      populacao_valida_todos_anos &
      contexto_completo_todos_anos &
      !pendencia_es &
      !pendencia_df &
      !pendencia_territorial_mt,
    
    # Motivo principal para um resumo sem dupla contagem.
    # Todos os indicadores de pendência são preservados.
    motivo_principal = case_when(
      pendencia_es ~ "ES: cobertura pendente",
      pendencia_df ~ "DF: correspondência territorial parcial",
      pendencia_territorial_mt ~
        "MT: grupo territorial a compatibilizar",
      !quatro_anos ~ "Sem os quatro anos",
      !populacao_valida_todos_anos ~
        "População inválida em pelo menos um ano",
      !contexto_completo_todos_anos ~
        "Indicadores socioambientais incompletos",
      TRUE ~ "Incluído no recorte provisório"
    )
  )

recorte <- base |>
  semi_join(
    elegibilidade |> filter(incluir_recorte),
    by = "codigo_ibge"
  )

if (nrow(recorte) == 0L) {
  stop("Nenhum município elegível. Confira os critérios.")
}

stopifnot(
  nrow(recorte) == 4L * n_distinct(recorte$codigo_ibge),
  all(recorte$populacao_valida),
  all(recorte$contexto_completo)
)

# 2. Definir renda fixa e limites dos quintis -------------------

message("3/4 — Criando os quintis municipais de renda...")

renda_municipal <- recorte |>
  distinct(codigo_ibge, renda_pc_media_2022)

# Se a renda variar entre anos, esta verificação interrompe.
stopifnot(
  !anyDuplicated(renda_municipal$codigo_ibge),
  !anyNA(renda_municipal$renda_pc_media_2022),
  all(is.finite(renda_municipal$renda_pc_media_2022)),
  all(renda_municipal$renda_pc_media_2022 >= 0)
)

cortes <- quantile(
  renda_municipal$renda_pc_media_2022,
  probs = c(0.20, 0.40, 0.60, 0.80),
  type = 7,
  names = FALSE
)

# Evitar criar cinco grupos artificiais quando os limites
# coincidem por excesso de empates.
if (length(unique(cortes)) != 4L) {
  stop(
    "Limites de renda repetidos. ",
    "Precisamos ajustar a estratificação sem separar empates."
  )
}

rotulos <- c(
  "Q1 - Menor renda",
  "Q2",
  "Q3",
  "Q4",
  "Q5 - Maior renda"
)

renda_municipal <- renda_municipal |>
  mutate(
    quintil_renda = cut(
      renda_pc_media_2022,
      breaks = c(-Inf, cortes, Inf),
      labels = rotulos,
      right = TRUE,
      ordered_result = TRUE
    )
  )

# Valores iguais de renda ficam no mesmo grupo.
# Por isso, os grupos podem ter tamanhos ligeiramente diferentes.

stopifnot(
  !anyNA(renda_municipal$quintil_renda),
  n_distinct(renda_municipal$quintil_renda) == 5L
)

recorte <- recorte |>
  left_join(
    renda_municipal |>
      select(codigo_ibge, quintil_renda),
    by = "codigo_ibge",
    relationship = "many-to-one"
  )

limites_quintis <- tibble(
  percentil = c(20L, 40L, 60L, 80L),
  renda_limite_reais = cortes
)

perfil_quintis <- renda_municipal |>
  group_by(quintil_renda, .drop = FALSE) |>
  summarise(
    municipios = n(),
    renda_minima = min(renda_pc_media_2022),
    renda_mediana = median(renda_pc_media_2022),
    renda_maxima = max(renda_pc_media_2022),
    .groups = "drop"
  )

# 3. Mostrar disponibilidade de casos por estrato ---------------
# Não calcular incidência agregada enquanto os NA não tiverem
# tratamento definido. Somar casos com na.rm=TRUE e dividir
# pela população de todo o grupo ocultaria essa pendência.

disponibilidade <- recorte |>
  group_by(ano, quintil_renda, .drop = FALSE) |>
  summarise(
    municipios = n(),
    
    com_linha_casos = sum(tem_linha_casos),
    
    sem_linha_casos = sum(!tem_linha_casos),
    
    percentual_sem_linha = 100 * mean(!tem_linha_casos),
    
    populacao_total_grupo = sum(populacao),
    
    populacao_municipios_sem_linha = sum(
      populacao[!tem_linha_casos]
    ),
    
    .groups = "drop"
  )

resumo_selecao <- elegibilidade |>
  count(motivo_principal, name = "municipios")

stopifnot(
  !anyNA(recorte$quintil_renda),
  !anyDuplicated(recorte[c("codigo_ibge", "ano")]),
  all(
    is.na(
      recorte$casos_provaveis_operacional[
        !recorte$tem_linha_casos
      ]
    )
  ),
  sum(perfil_quintis$municipios) ==
    n_distinct(recorte$codigo_ibge)
)

# 4. Salvar ----------------------------------------------------

message("4/4 — Salvando o recorte e a estratificação...")

saveRDS(
  recorte,
  "dados_tratados/base_recorte_provisorio_quintis_renda.rds"
)

write_excel_csv2(
  recorte,
  "dados_tratados/base_recorte_provisorio_quintis_renda.csv"
)

relatorios <- list(
  recorte_elegibilidade_municipios = elegibilidade,
  recorte_resumo_selecao = resumo_selecao,
  renda_limites_quintis = limites_quintis,
  renda_perfil_quintis = perfil_quintis,
  renda_disponibilidade_casos_por_quintil = disponibilidade
)

iwalk(relatorios, function(tabela, nome) {
  write_excel_csv2(
    tabela,
    file.path("resultados/tabelas", paste0(nome, ".csv"))
  )
})

writeLines(
  c(
    "ETAPA 26 — RECORTE PROVISÓRIO E QUINTIS DE RENDA",
    "",
    "Critérios: quatro anos, população válida e contexto completo.",
    "Separados provisoriamente: ES, DF e grupo territorial",
    "Boa Esperança do Norte–Nova Ubiratã–Sorriso.",
    "As exclusões são metodológicas e ainda serão reavaliadas.",
    "Este recorte não representa automaticamente todo o Brasil.",
    "",
    "Presença de casos não foi critério de inclusão.",
    "Ausência de linha de casos permanece NA.",
    "",
    "Quintis calculados por município, sem ponderação populacional.",
    "Renda: média municipal domiciliar per capita do Censo 2022.",
    "Limites: quantis de 20%, 40%, 60% e 80%, método R type=7.",
    "Intervalos fechados à direita; empates não são separados.",
    "Mesmos limites e grupos nos quatro anos.",
    "Q1: municípios de menor renda; Q5: de maior renda.",
    "Não são quintis da renda individual dos moradores.",
    "",
    "Nenhuma incidência agregada ou medida de desigualdade",
    "foi calculada nesta etapa."
  ),
  "dados_tratados/recorte_quintis_renda_notas.txt"
)

cat("\nSELEÇÃO DOS MUNICÍPIOS\n")
print(resumo_selecao, n = Inf, width = Inf)

cat("\nPERFIL DOS QUINTIS DE RENDA\n")
print(perfil_quintis, n = Inf, width = Inf)

cat("\nDISPONIBILIDADE DE CASOS POR ANO E QUINTIL\n")
print(disponibilidade, n = Inf, width = Inf)

cat(
  "\nMunicípios no recorte:",
  n_distinct(recorte$codigo_ibge),
  "\nLinhas município-ano:",
  nrow(recorte),
  "\n"
)

message("Etapa 26 concluída. Recorte e quintis salvos.")