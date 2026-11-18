library(tidyverse)

# 1. Conferir os arquivos
arquivo <- "dados_brutos/populacao_ms_2022_2025.csv"
arquivo_base <- "dados_tratados/base_municipal_2022_com_saneamento.rds"

if (!file.exists(arquivo)) {
  stop("Salve o CSV do TabNet em: ", arquivo)
}

if (!file.exists(arquivo_base)) {
  stop("Base de saneamento não encontrada. Confira a etapa 07.")
}

dir.create(
  "resultados/tabelas",
  recursive = TRUE,
  showWarnings = FALSE
)

# 2. Identificar o cabeçalho e preservar as notas da exportação
linhas <- read_lines(
  arquivo,
  locale = locale(encoding = "Latin1")
)

posicao_cabecalho <- which(
  str_detect(linhas, '^"Município";')
)

stopifnot(length(posicao_cabecalho) == 1L)

posicao_total <- which(str_detect(linhas, '^"Total";'))

stopifnot(
  length(posicao_total) == 1L,
  posicao_total > posicao_cabecalho
)

# Ler somente cabeçalho, municípios e total.
# Isso impede que as notas de rodapé entrem na tabela.
trecho_tabela <- paste(
  linhas[posicao_cabecalho:posicao_total],
  collapse = "\n"
)

tabela <- read_delim(
  I(trecho_tabela),
  delim = ";",
  col_types = cols(.default = col_character()),
  trim_ws = TRUE,
  show_col_types = FALSE
)

stopifnot(
  identical(
    names(tabela),
    c("Município", "2022", "2023", "2024", "2025")
  )
)

names(tabela)[1] <- "municipio_tabnet"

# 3. Separar o total publicado
total_publicado <- tabela |>
  filter(municipio_tabnet == "Total") |>
  pivot_longer(
    cols = -municipio_tabnet,
    names_to = "ano",
    values_to = "total_original"
  ) |>
  mutate(
    ano = as.integer(ano),
    total_tabnet = as.numeric(total_original)
  ) |>
  select(ano, total_tabnet)

stopifnot(
  nrow(total_publicado) == 4L,
  !anyNA(total_publicado$total_tabnet)
)

# 4. Organizar uma linha por município e ano
municipios <- tabela |>
  filter(str_detect(municipio_tabnet, "^[0-9]{6} "))

stopifnot(
  nrow(municipios) + 1L == nrow(tabela),
  !anyDuplicated(municipios$municipio_tabnet)
)

populacao_ms <- municipios |>
  pivot_longer(
    cols = all_of(as.character(2022:2025)),
    names_to = "ano",
    values_to = "valor_original"
  ) |>
  mutate(
    codigo_datasus = str_sub(municipio_tabnet, 1, 6),
    municipio_fonte = str_remove(
      municipio_tabnet,
      "^[0-9]{6}\\s+"
    ),
    ano = as.integer(ano),
    
    # Preservar símbolos como ausência de denominador utilizável.
    populacao = suppressWarnings(
      as.numeric(
        if_else(
          str_detect(valor_original, "^[0-9]+$"),
          valor_original,
          NA_character_
        )
      )
    )
  )

# 5. Conferir as ausências conhecidas
pendencias <- populacao_ms |>
  filter(is.na(populacao))

stopifnot(
  nrow(pendencias) == 3L,
  all(pendencias$codigo_datasus == "510183"),
  setequal(pendencias$ano, 2022:2024),
  all(pendencias$valor_original == "-"),
  all(
    is.finite(populacao_ms$populacao[!is.na(populacao_ms$populacao)])
  ),
  all(populacao_ms$populacao > 0, na.rm = TRUE)
)

# 6. Relacionar códigos DATASUS (6 dígitos) e IBGE (7 dígitos)
# Usar a correspondência existente; não inventar o dígito final.
base <- readRDS(arquivo_base)

chaves <- base |>
  transmute(
    codigo_ibge = as.character(codigo_ibge),
    codigo_datasus = str_sub(codigo_ibge, 1, 6)
  ) |>
  bind_rows(
    tibble(
      codigo_ibge = "5101837",
      codigo_datasus = "510183"
    )
  ) |>
  distinct()

stopifnot(
  !anyDuplicated(chaves$codigo_datasus),
  !anyDuplicated(chaves$codigo_ibge)
)

populacao_ms <- populacao_ms |>
  left_join(
    chaves,
    by = "codigo_datasus",
    relationship = "many-to-one"
  ) |>
  mutate(
    denominador_disponivel = !is.na(populacao),
    
    # Sinalização inicial; não é uma auditoria territorial completa.
    conferir_mudanca_territorial = codigo_datasus %in%
      c("510183", "510624", "510792"),
    
    fonte_populacao = "RIPSA / CGIAE / SVSA / MS — série 2000–2025"
  ) |>
  select(
    codigo_ibge,
    codigo_datasus,
    municipio_fonte,
    ano,
    populacao,
    valor_original,
    denominador_disponivel,
    conferir_mudanca_territorial,
    fonte_populacao
  ) |>
  arrange(codigo_ibge, ano)

stopifnot(
  !anyNA(populacao_ms$codigo_ibge),
  nrow(populacao_ms) ==
    nrow(distinct(populacao_ms, codigo_ibge, ano))
)

# 7. Conferir as somas contra os totais do próprio arquivo
resumo <- populacao_ms |>
  group_by(ano) |>
  summarise(
    registros = n(),
    municipios_com_populacao = sum(denominador_disponivel),
    sem_denominador = sum(!denominador_disponivel),
    soma_valores_numericos = sum(populacao, na.rm = TRUE),
    .groups = "drop"
  ) |>
  left_join(
    total_publicado,
    by = "ano",
    relationship = "one-to-one"
  ) |>
  mutate(
    diferenca_total = soma_valores_numericos - total_tabnet
  )

stopifnot(all(resumo$diferenca_total == 0))

# 8. Salvar a série e os relatórios
saveRDS(
  populacao_ms,
  "dados_tratados/populacao_ms_2022_2025.rds"
)

write_excel_csv2(
  populacao_ms,
  "dados_tratados/populacao_ms_2022_2025.csv"
)

write_excel_csv2(
  resumo,
  "resultados/tabelas/conferencia_populacao_ms.csv"
)

write_excel_csv2(
  filter(populacao_ms, !denominador_disponivel),
  "resultados/tabelas/populacao_ms_sem_denominador.csv"
)

# Preservar os textos de identificação e as notas do arquivo.
notas_fonte <- c(
  linhas[seq_len(posicao_cabecalho - 1L)],
  if (posicao_total < length(linhas)) {
    linhas[(posicao_total + 1L):length(linhas)]
  },
  "",
  paste("Data da importação:", Sys.Date()),
  "Os símbolos '-' foram preservados no campo valor_original.",
  "Não foram imputados denominadores.",
  "Compatibilização com casos e indicadores sociais ainda pendente."
)

writeLines(
  notas_fonte,
  "dados_tratados/populacao_ms_notas_fonte.txt"
)

# 9. Mostrar a conferência
print(resumo, width = Inf)

cat("\nREGISTROS SEM DENOMINADOR\n")

print(
  populacao_ms |>
    filter(!denominador_disponivel) |>
    select(codigo_ibge, municipio_fonte, ano, valor_original),
  width = Inf
)

message(
  "Série populacional importada e totais conferidos. ",
  "Ainda não integrada aos casos de dengue."
)