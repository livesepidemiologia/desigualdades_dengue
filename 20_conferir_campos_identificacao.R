# ============================================================
# 20 — Conferir campos disponíveis nos arquivos de dengue
# ============================================================
# Lê apenas os cabeçalhos de 2022 a 2025.
# Não junta bases e não remove registros.
# A presença de um campo não garante que seja uma chave única.
# ============================================================

library(tidyverse)

# 1. Preparar a pasta de resultados

pasta_saida <- "resultados/tabelas"

dir.create(
  pasta_saida,
  recursive = TRUE,
  showWarnings = FALSE
)

anos <- 2022:2025
estruturas <- vector("list", length(anos))

# 2. Ler somente o cabeçalho de cada arquivo

for (i in seq_along(anos)) {
  
  ano_atual <- anos[[i]]
  
  message("Conferindo o cabeçalho de ", ano_atual, "...")
  
  pasta_ano <- file.path(
    "dados_brutos",
    "dengue",
    as.character(ano_atual)
  )
  
  arquivos <- list.files(
    pasta_ano,
    pattern = "\\.csv$",
    full.names = TRUE,
    recursive = TRUE,
    ignore.case = TRUE
  )
  
  if (length(arquivos) != 1L) {
    stop(
      "Era esperado um único CSV na pasta: ",
      pasta_ano
    )
  }
  
  cabecalho <- read_delim(
    arquivos[[1]],
    delim = NULL,
    n_max = 0,
    col_types = cols(.default = col_character()),
    name_repair = "minimal",
    show_col_types = FALSE,
    progress = FALSE
  )
  
  nomes_originais <- names(cabecalho)
  nomes_padronizados <- toupper(trimws(nomes_originais))
  
  if (
    length(nomes_originais) <= 1L ||
    anyNA(nomes_padronizados) ||
    any(nomes_padronizados == "") ||
    anyDuplicated(nomes_padronizados) > 0L
  ) {
    stop(
      "O cabeçalho de ",
      ano_atual,
      " precisa ser conferido."
    )
  }
  
  estruturas[[i]] <- tibble(
    ano_arquivo = ano_atual,
    arquivo = basename(arquivos[[1]]),
    posicao = seq_along(nomes_originais),
    coluna_original = nomes_originais,
    coluna = nomes_padronizados
  )
}

estrutura_completa <- bind_rows(estruturas)

# 3. Comparar a presença das colunas entre os anos

comparacao <- estrutura_completa |>
  distinct(ano_arquivo, coluna) |>
  mutate(presente = TRUE) |>
  pivot_wider(
    names_from = ano_arquivo,
    values_from = presente,
    names_prefix = "ano_",
    values_fill = FALSE
  ) |>
  arrange(coluna)

# 4. Procurar nomes candidatos à identificação do registro
# É uma busca exploratória: não define uma chave de deduplicação.

campos_candidatos <- comparacao |>
  filter(
    str_detect(
      coluna,
      paste0(
        "NOTIF|NOTIFIC|",
        "^NU_NOT|^NUM_NOT|^ID_NOT|",
        "NU_REG|ID_REG|",
        "CO_UNI|ID_UNI|",
        "ID_MUNICIP|SG_UF_NOT|",
        "ID_AGRAVO|NU_ANO|",
        "DT_DIGITA|DT_ENCERRA|",
        "ID_SINAN|^ID$|^UUID$"
      )
    )
  )

# 5. Listar diferenças de estrutura entre os arquivos

colunas_ano <- paste0("ano_", anos)

diferencas <- comparacao |>
  filter(
    if_any(
      all_of(colunas_ano),
      ~ !.x
    )
  )

resumo <- estrutura_completa |>
  count(
    ano_arquivo,
    arquivo,
    name = "numero_colunas"
  )

# 6. Salvar os relatórios

write_excel_csv2(
  estrutura_completa,
  file.path(
    pasta_saida,
    "dengue_2022_2025_estrutura_completa.csv"
  )
)

write_excel_csv2(
  comparacao,
  file.path(
    pasta_saida,
    "dengue_2022_2025_comparacao_colunas.csv"
  )
)

write_excel_csv2(
  campos_candidatos,
  file.path(
    pasta_saida,
    "dengue_2022_2025_campos_candidatos.csv"
  )
)

write_excel_csv2(
  diferencas,
  file.path(
    pasta_saida,
    "dengue_2022_2025_diferencas_colunas.csv"
  )
)

# 7. Mostrar resultados

cat("\nRESUMO DOS ARQUIVOS\n")
print(resumo, n = Inf, width = Inf)

cat("\nCAMPOS CANDIDATOS PARA CONFERÊNCIA\n")
print(campos_candidatos, n = Inf, width = Inf)

cat("\nDIFERENÇAS DE COLUNAS ENTRE OS ANOS\n")

if (nrow(diferencas) == 0L) {
  cat("Os quatro arquivos possuem os mesmos nomes de colunas.\n")
} else {
  print(diferencas, n = Inf, width = Inf)
}

cat("\nLISTA COMPLETA DAS COLUNAS\n")
cat(
  paste(sort(unique(estrutura_completa$coluna)), collapse = ", "),
  "\n"
)

message(
  "Cabeçalhos conferidos e relatórios salvos. ",
  "Nenhuma base foi unida ou deduplicada."
)