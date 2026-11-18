# ============================================================
# 15 — Conferir dengue de 2022 — versão otimizada
# ============================================================
# Usa o RDS já salvo.
# Corrige os percentuais de ausência.
# Converte apenas datas distintas.
# Não exclui registros e não altera o RDS original.
# ============================================================

library(tidyverse)

# 1. Ler o arquivo salvo

arquivo <- paste0(
  "dados_tratados/",
  "dengue_2022_campos_selecionados.rds"
)

if (!file.exists(arquivo)) {
  stop("Arquivo RDS não encontrado. Confira a pasta do projeto.")
}

message("1/5 — Lendo o RDS...")

dengue <- readRDS(arquivo)

campos <- c(
  "ID_AGRAVO", "DT_NOTIFIC", "NU_ANO",
  "DT_SIN_PRI", "ID_MN_RESI", "SG_UF",
  "CLASSI_FIN", "CRITERIO", "EVOLUCAO"
)

stopifnot(
  nrow(dengue) > 0L,
  all(campos %in% names(dengue))
)

pasta <- "resultados/tabelas"

dir.create(
  pasta,
  recursive = TRUE,
  showWarnings = FALSE
)

# 2. Calcular preenchimento e frequências

message("2/5 — Conferindo preenchimento e códigos...")

preenchimento <- map_dfr(
  campos,
  function(nome_campo) {
    
    valores <- dengue[[nome_campo]]
    falta <- is.na(valores) | trimws(valores) == ""
    
    quantidade <- sum(falta)
    total <- length(valores)
    percentual <- 100 * quantidade / total
    
    tibble(
      campo = nome_campo,
      registros = total,
      ausentes = quantidade,
      percentual_ausente = round(percentual, 4)
    )
  }
)

stopifnot(
  all(between(
    preenchimento$percentual_ausente,
    0,
    100
  ))
)

frequencias <- map_dfr(
  c(
    "ID_AGRAVO", "NU_ANO", "SG_UF",
    "CLASSI_FIN", "CRITERIO", "EVOLUCAO"
  ),
  function(nome_campo) {
    
    dengue |>
      transmute(valor = .data[[nome_campo]]) |>
      count(valor, name = "registros", sort = TRUE) |>
      mutate(campo = nome_campo, .before = 1)
  }
)

# 3. Conferir códigos de residência

message("3/5 — Conferindo códigos de residência...")

codigos_residencia <- dengue |>
  transmute(codigo = str_trim(ID_MN_RESI)) |>
  count(codigo, name = "registros") |>
  mutate(
    formato = case_when(
      is.na(codigo) | codigo == "" ~ "Ausente",
      str_detect(codigo, "^[0-9]{6}$") ~ "6 dígitos",
      str_detect(codigo, "^[0-9]{7}$") ~ "7 dígitos",
      TRUE ~ "Outro formato"
    )
  ) |>
  group_by(formato) |>
  summarise(
    registros = sum(registros),
    .groups = "drop"
  )

# 4. Conferir apenas as datas distintas
# A coluna registros preserva a frequência de cada valor.

message("4/5 — Conferindo datas distintas...")

conferir_datas <- function(nome_campo) {
  
  message("   Processando ", nome_campo, "...")
  
  tabela <- tibble(
    valor_original = dengue[[nome_campo]]
  ) |>
    count(
      valor_original,
      name = "registros"
    )
  
  valores <- str_trim(tabela$valor_original)
  
  ausente <- is.na(valores) | valores == ""
  
  formato_iso <- (
    !ausente &
      str_detect(
        valores,
        "^[0-9]{4}-[0-9]{2}-[0-9]{2}$"
      )
  )
  
  datas <- rep(
    as.Date(NA_character_),
    length(valores)
  )
  
  datas[formato_iso] <- suppressWarnings(
    as.Date(
      valores[formato_iso],
      format = "%Y-%m-%d"
    )
  )
  
  valida <- (
    formato_iso &
      !is.na(datas) &
      coalesce(
        format(datas, "%Y-%m-%d") == valores,
        FALSE
      )
  )
  
  tabela |>
    mutate(
      campo = nome_campo,
      situacao = case_when(
        ausente ~ "Ausente",
        valida ~ "Data válida",
        TRUE ~ "Data inválida ou formato inesperado"
      ),
      ano = if_else(
        valida,
        format(datas, "%Y"),
        NA_character_
      ),
      .before = 1
    )
}

datas_detalhadas <- map_dfr(
  c("DT_NOTIFIC", "DT_SIN_PRI"),
  conferir_datas
)

resumo_datas <- datas_detalhadas |>
  group_by(campo, situacao, ano) |>
  summarise(
    registros = sum(registros),
    .groups = "drop"
  )

totais_datas <- resumo_datas |>
  group_by(campo) |>
  summarise(
    total = sum(registros),
    .groups = "drop"
  )

stopifnot(
  all(totais_datas$total == nrow(dengue)),
  sum(codigos_residencia$registros) == nrow(dengue)
)

# 5. Salvar os relatórios

message("5/5 — Salvando os relatórios...")

relatorios <- list(
  dengue_2022_preenchimento = preenchimento,
  dengue_2022_frequencias_codigos = frequencias,
  dengue_2022_formatos_residencia = codigos_residencia,
  dengue_2022_conferencia_anos_datas = resumo_datas,
  dengue_2022_datas_distintas = datas_detalhadas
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

# 6. Mostrar os resultados

cat(
  "\nTOTAL DE REGISTROS:",
  format(
    nrow(dengue),
    big.mark = ".",
    decimal.mark = ",",
    scientific = FALSE
  ),
  "\n"
)

cat("\nPREENCHIMENTO CORRIGIDO — PERCENTUAIS EM %\n")
print(preenchimento, n = Inf, width = Inf)

cat("\nAGRAVO, ANO E CLASSIFICAÇÃO FINAL\n")
print(
  frequencias |>
    filter(
      campo %in% c(
        "ID_AGRAVO", "NU_ANO", "CLASSI_FIN"
      )
    ),
  n = Inf,
  width = Inf
)

cat("\nFORMATOS DOS CÓDIGOS DE RESIDÊNCIA\n")
print(codigos_residencia, n = Inf, width = Inf)

cat("\nCONFERÊNCIA DOS ANOS DAS DATAS\n")
print(resumo_datas, n = Inf, width = Inf)

message(
  "Conferência concluída. ",
  "Relatórios salvos e RDS original preservado."
)