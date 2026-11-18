# ============================================================
# 27 — Taxas por quintil de renda: dois cenários
#
# A: ausência de linha = zero registro no arquivo.
#    Denominador: toda a população do recorte.
#
# B: somente municípios com linha de casos.
#    Denominador: população desses mesmos municípios.
#
# Taxa do grupo = soma dos casos / soma da população * 100000.
# Não utilizar a média simples das taxas municipais.
#
# Quintis e recorte permanecem os definidos na etapa 26.
# A base original não é modificada.
# ============================================================

library(tidyverse)

pasta_projeto <- path.expand("~/desigualdades_dengue")

if (!dir.exists(pasta_projeto)) {
  stop("Pasta do projeto não encontrada.")
}

setwd(pasta_projeto)

arquivo <- paste0(
  "dados_tratados/",
  "base_recorte_provisorio_quintis_renda.rds"
)

if (!file.exists(arquivo)) {
  stop("Execute primeiro a etapa 26.")
}

dir.create(
  "resultados/tabelas",
  recursive = TRUE,
  showWarnings = FALSE
)

# 1. Ler e conferir -------------------------------------------

message("1/4 — Lendo o recorte e conferindo os campos...")

base <- readRDS(arquivo)

campos <- c(
  "codigo_ibge",
  "ano",
  "quintil_renda",
  "populacao",
  "tem_linha_casos",
  "casos_provaveis_operacional"
)

if (!all(campos %in% names(base))) {
  stop("A base não contém todos os campos necessários.")
}

stopifnot(
  !anyDuplicated(base[c("codigo_ibge", "ano")]),
  !anyNA(base$quintil_renda),
  !anyNA(base$tem_linha_casos),
  !anyNA(base$populacao),
  all(is.finite(base$populacao)),
  all(base$populacao > 0),
  setequal(unique(base$ano), 2022:2025),
  
  !anyNA(
    base$casos_provaveis_operacional[base$tem_linha_casos]
  ),
  
  all(
    is.na(
      base$casos_provaveis_operacional[!base$tem_linha_casos]
    )
  ),
  
  all(
    base$casos_provaveis_operacional[
      base$tem_linha_casos
    ] >= 0
  )
)

# Criar variáveis auxiliares sem alterar o campo original.
base_calculo <- base |>
  mutate(
    quintil_numero = match(
      as.character(quintil_renda),
      c("Q1 - Menor renda", "Q2", "Q3", "Q4", "Q5 - Maior renda")
    ),
    
    casos_cenario_a = if_else(
      tem_linha_casos,
      as.double(casos_provaveis_operacional),
      0
    ),
    
    populacao_com_linha = if_else(
      tem_linha_casos,
      as.double(populacao),
      0
    )
  )

stopifnot(!anyNA(base_calculo$quintil_numero))

# 2. Somar casos e denominadores por grupo ---------------------

message("2/4 — Calculando as taxas dos dois cenários...")

comparacao <- base_calculo |>
  group_by(ano, quintil_numero, quintil_renda) |>
  summarise(
    municipios_total = n(),
    municipios_com_linha = sum(tem_linha_casos),
    municipios_sem_linha = sum(!tem_linha_casos),
    
    casos_registrados = sum(casos_cenario_a),
    
    denominador_a = sum(populacao),
    denominador_b = sum(populacao_com_linha),
    
    .groups = "drop"
  ) |>
  mutate(
    percentual_populacao_sem_linha =
      100 * (denominador_a - denominador_b) / denominador_a,
    
    taxa_a_100mil =
      100000 * casos_registrados / denominador_a,
    
    taxa_b_100mil =
      100000 * casos_registrados /
      na_if(denominador_b, 0),
    
    diferenca_b_menos_a =
      taxa_b_100mil - taxa_a_100mil,
    
    variacao_percentual_b_vs_a =
      100 * diferenca_b_menos_a /
      na_if(taxa_a_100mil, 0)
  ) |>
  arrange(ano, quintil_numero)

stopifnot(
  nrow(comparacao) == 20L,
  all(comparacao$denominador_b <= comparacao$denominador_a),
  all(comparacao$denominador_b > 0),
  all(
    comparacao$taxa_b_100mil >=
      comparacao$taxa_a_100mil - 1e-8
  )
)

# Formato longo para os próximos gráficos.
taxas <- bind_rows(
  comparacao |>
    transmute(
      ano,
      quintil_numero,
      quintil_renda,
      cenario = "A",
      descricao = "Todos os municípios: zero registro se sem linha",
      municipios = municipios_total,
      casos = casos_registrados,
      populacao = denominador_a,
      taxa_100mil = taxa_a_100mil
    ),
  
  comparacao |>
    transmute(
      ano,
      quintil_numero,
      quintil_renda,
      cenario = "B",
      descricao = "Somente municípios com linha de casos",
      municipios = municipios_com_linha,
      casos = casos_registrados,
      populacao = denominador_b,
      taxa_100mil = taxa_b_100mil
    )
) |>
  arrange(cenario, ano, quintil_numero)

# 3. Diferença e razão entre os extremos -----------------------

message("3/4 — Calculando diferença e razão Q1/Q5...")

extremos <- taxas |>
  filter(quintil_numero %in% c(1L, 5L)) |>
  select(ano, cenario, quintil_numero, taxa_100mil) |>
  pivot_wider(
    names_from = quintil_numero,
    values_from = taxa_100mil,
    names_prefix = "taxa_q"
  ) |>
  mutate(
    diferenca_q1_menos_q5 = taxa_q1 - taxa_q5,
    
    razao_q1_sobre_q5 =
      taxa_q1 / na_if(taxa_q5, 0),
    
    situacao_razao = if_else(
      taxa_q5 == 0,
      "Indefinida: taxa de Q5 igual a zero",
      "Calculada"
    )
  ) |>
  arrange(ano, cenario)

stopifnot(
  nrow(extremos) == 8L,
  !anyNA(extremos$taxa_q1),
  !anyNA(extremos$taxa_q5)
)

# Conferir que os agrupamentos preservam os casos registrados.
conferencia <- base_calculo |>
  group_by(ano) |>
  summarise(
    casos_na_base = sum(casos_cenario_a),
    .groups = "drop"
  ) |>
  left_join(
    comparacao |>
      group_by(ano) |>
      summarise(
        casos_nos_quintis = sum(casos_registrados),
        .groups = "drop"
      ),
    by = "ano",
    relationship = "one-to-one"
  ) |>
  mutate(
    diferenca = casos_nos_quintis - casos_na_base
  )

stopifnot(all(conferencia$diferenca == 0))

# 4. Salvar ----------------------------------------------------

message("4/4 — Salvando as taxas e as medidas entre extremos...")

saveRDS(
  taxas,
  "dados_tratados/taxas_quintis_renda_cenarios.rds"
)

saveRDS(
  extremos,
  "dados_tratados/desigualdade_extremos_renda_cenarios.rds"
)

relatorios <- list(
  taxas_renda_comparacao_cenarios = comparacao,
  taxas_renda_cenarios_formato_longo = taxas,
  desigualdade_renda_extremos_cenarios = extremos,
  taxas_renda_conferencia_contagens = conferencia
)

iwalk(relatorios, function(tabela, nome) {
  write_excel_csv2(
    tabela,
    file.path("resultados/tabelas", paste0(nome, ".csv"))
  )
})

writeLines(
  c(
    "ETAPA 27 — TAXAS POR QUINTIL E CENÁRIOS",
    "",
    "Recorte e quintis fixos da etapa 26.",
    "Unidade temporal: ano epidemiológico.",
    "Taxas por 100 mil habitantes.",
    "Taxa agregada: soma dos casos / soma da população.",
    "",
    "Cenário A:",
    "Ausência de linha tratada como zero registro no arquivo.",
    "Toda a população do recorte permanece no denominador.",
    "Não implica ausência real de doença nem cobertura completa.",
    "",
    "Cenário B:",
    "Somente municípios com linha de casos, incluindo sua população.",
    "Não estima a taxa de todos os municípios do recorte.",
    "A seleção pode depender da ocorrência e do registro de casos.",
    "",
    "Os cenários têm o mesmo numerador registrado.",
    "A diferença entre taxas decorre dos denominadores.",
    "Não são limites de confiança nem limites da incidência real.",
    "Não constituem uma correção para subnotificação.",
    "",
    "Medidas entre extremos:",
    "Diferença = taxa Q1 - taxa Q5, por 100 mil habitantes.",
    "Razão = taxa Q1 / taxa Q5.",
    "Razão indefinida quando a taxa de Q5 é zero.",
    "Resultados descritivos, brutos, sem ajuste por confundidores.",
    "Quintis descrevem renda municipal, não renda individual.",
    "",
    "Base original preservada; nenhum NA foi substituído nela."
  ),
  "dados_tratados/taxas_quintis_cenarios_notas.txt"
)

cat("\nTAXAS POR QUINTIL — COMPARAÇÃO DOS CENÁRIOS\n")

print(
  comparacao |>
    select(
      ano,
      quintil_renda,
      casos_registrados,
      percentual_populacao_sem_linha,
      taxa_a_100mil,
      taxa_b_100mil,
      variacao_percentual_b_vs_a
    ),
  n = Inf,
  width = Inf
)

cat("\nDESIGUALDADE ENTRE Q1 E Q5\n")
print(extremos, n = Inf, width = Inf)

cat("\nCONFERÊNCIA DAS CONTAGENS\n")
print(conferencia, n = Inf, width = Inf)

message("Etapa 27 concluída. Taxas e medidas entre extremos salvas.")