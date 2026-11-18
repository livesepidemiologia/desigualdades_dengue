# ============================================================
# 19 — Baixar, importar e conferir dengue de 2025
# ============================================================
# Preserva todas as linhas e seleciona nove colunas.
# Confere as datas distintas para reduzir o processamento.
# Não calcula incidência nem altera os arquivos anteriores.
# ============================================================

library(tidyverse)
library(httr2)

# 1. Preparar caminhos

pasta_brutos <- "dados_brutos/dengue"
pasta_csv <- file.path(pasta_brutos, "2025")
pasta_relatorios <- "resultados/tabelas"

for (pasta in c(
  pasta_brutos,
  pasta_csv,
  pasta_relatorios,
  "dados_tratados"
)) {
  dir.create(
    pasta,
    recursive = TRUE,
    showWarnings = FALSE
  )
}

url <- paste0(
  "https://s3.sa-east-1.amazonaws.com/",
  "ckan.saude.gov.br/SINAN/Dengue/csv/",
  "DENGBR25.csv.zip"
)

arquivo_zip <- file.path(
  pasta_brutos,
  "DENGBR25.csv.zip"
)

# 2. Baixar diretamente para o disco

message("1/5 — Conferindo o download de 2025...")

if (!file.exists(arquivo_zip)) {
  
  temporario <- paste0(arquivo_zip, ".download")
  
  resposta <- request(url) |>
    req_timeout(3600) |>
    req_retry(max_tries = 3) |>
    req_perform(path = temporario)
  
  conteudo <- unzip(temporario, list = TRUE)
  
  if (nrow(conteudo) == 0L) {
    stop("O download não contém arquivos válidos.")
  }
  
  if (!file.rename(temporario, arquivo_zip)) {
    stop("Não foi possível salvar o ZIP definitivo.")
  }
  
  writeLines(
    c(
      "Fonte: Ministério da Saúde — Sinan/Dengue.",
      "Recurso: Dengue — 2025.",
      paste("URL:", url),
      paste(
        "Download:",
        format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")
      ),
      paste(
        "Última modificação informada pelo servidor:",
        resp_header(resposta, "last-modified")
      ),
      paste(
        "MD5 local:",
        unname(tools::md5sum(arquivo_zip))
      )
    ),
    file.path(pasta_brutos, "DENGBR25_fonte.txt")
  )
  
} else {
  message("Utilizando o ZIP já salvo.")
}

# 3. Identificar e extrair o CSV

message("2/5 — Conferindo a extração...")

conteudo <- unzip(arquivo_zip, list = TRUE)

candidatos <- conteudo |>
  filter(
    str_detect(
      Name,
      regex("\\.csv$", ignore_case = TRUE)
    )
  )

if (nrow(candidatos) != 1L) {
  print(conteudo)
  stop("Era esperado um único CSV dentro do ZIP.")
}

nome_csv <- candidatos$Name[[1]]

if (
  str_detect(nome_csv, "^[/\\\\]|^[A-Za-z]:") ||
  any(str_split(nome_csv, "[/\\\\]")[[1]] == "..")
) {
  stop("O caminho do CSV precisa ser conferido.")
}

arquivo_csv <- file.path(pasta_csv, nome_csv)
tamanho_esperado <- candidatos$Length[[1]]

extrair <- !file.exists(arquivo_csv)

if (!extrair) {
  extrair <- file.info(arquivo_csv)$size != tamanho_esperado
}

if (extrair) {
  unzip(
    arquivo_zip,
    files = nome_csv,
    exdir = pasta_csv,
    overwrite = TRUE
  )
}

if (
  !file.exists(arquivo_csv) ||
  file.info(arquivo_csv)$size != tamanho_esperado
) {
  stop("CSV extraído ausente ou incompleto.")
}

# 4. Importar as colunas selecionadas

message("3/5 — Importando as colunas selecionadas...")

campos <- c(
  "ID_AGRAVO", "DT_NOTIFIC", "NU_ANO",
  "DT_SIN_PRI", "ID_MN_RESI", "SG_UF",
  "CLASSI_FIN", "CRITERIO", "EVOLUCAO"
)

cabecalho <- read_delim(
  arquivo_csv,
  delim = NULL,
  n_max = 0,
  col_types = cols(.default = col_character()),
  name_repair = "minimal",
  show_col_types = FALSE
)

originais <- names(cabecalho)
padronizados <- toupper(trimws(originais))

if (
  anyDuplicated(padronizados) > 0L ||
  !all(campos %in% padronizados)
) {
  print(originais)
  stop("Os nomes das colunas precisam ser conferidos.")
}

# Preservar também a lista completa de campos do CSV.
write_excel_csv2(
  tibble(
    posicao = seq_along(originais),
    coluna_original = originais
  ),
  file.path(
    pasta_relatorios,
    "dengue_2025_estrutura.csv"
  )
)

selecionadas <- originais[match(campos, padronizados)]

dengue_2025 <- read_delim(
  arquivo_csv,
  delim = NULL,
  col_select = all_of(selecionadas),
  col_types = cols(.default = col_character()),
  locale = locale(encoding = "UTF-8"),
  trim_ws = TRUE,
  name_repair = "minimal",
  show_col_types = FALSE,
  progress = TRUE,
  num_threads = 1
)

names(dengue_2025) <- toupper(
  trimws(names(dengue_2025))
)

problemas <- problems(dengue_2025)

write_excel_csv2(
  problemas,
  file.path(
    pasta_relatorios,
    "dengue_2025_problemas_leitura.csv"
  )
)

if (nrow(problemas) > 0L) {
  print(problemas, n = 20, width = Inf)
  stop("Há problemas de leitura. Confira o relatório.")
}

stopifnot(nrow(dengue_2025) > 0L)

# 5. Conferir preenchimento e classificação

message("4/5 — Conferindo os registros...")

preenchimento <- map_dfr(
  campos,
  function(nome_campo) {
    
    valores <- dengue_2025[[nome_campo]]
    falta <- is.na(valores) | trimws(valores) == ""
    
    total <- length(valores)
    quantidade <- sum(falta)
    percentual <- 100 * quantidade / total
    
    tibble(
      campo = nome_campo,
      registros = total,
      ausentes = quantidade,
      percentual_ausente = round(percentual, 4)
    )
  }
)

cruzamento <- dengue_2025 |>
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

# 6. Conferir datas distintas

conferir_datas <- function(nome_campo) {
  
  message("   Conferindo ", nome_campo, "...")
  
  tabela <- tibble(
    valor_original = dengue_2025[[nome_campo]]
  ) |>
    count(valor_original, name = "registros")
  
  valores <- str_trim(tabela$valor_original)
  ausente <- is.na(valores) | valores == ""
  
  formato_iso <- (
    !ausente &
      str_detect(valores, "^[0-9]{4}-[0-9]{2}-[0-9]{2}$")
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
  all(totais_datas$total == nrow(dengue_2025)),
  sum(cruzamento$registros) == nrow(dengue_2025),
  all(between(preenchimento$percentual_ausente, 0, 100))
)

# 7. Salvar os dados e relatórios

message("5/5 — Salvando os dados e relatórios...")

saveRDS(
  dengue_2025,
  "dados_tratados/dengue_2025_campos_selecionados.rds"
)

relatorios <- list(
  dengue_2025_preenchimento = preenchimento,
  dengue_2025_agravo_classificacao = cruzamento,
  dengue_2025_datas_distintas = datas_detalhadas,
  dengue_2025_conferencia_anos_datas = resumo_datas
)

iwalk(
  relatorios,
  function(tabela, nome) {
    write_excel_csv2(
      tabela,
      file.path(pasta_relatorios, paste0(nome, ".csv"))
    )
  }
)

# 8. Mostrar resultados

cat(
  "\nTOTAL DE REGISTROS NO ARQUIVO DE 2025:",
  format(
    nrow(dengue_2025),
    big.mark = ".",
    decimal.mark = ",",
    scientific = FALSE
  ),
  "\n"
)

cat("\nPREENCHIMENTO — PERCENTUAIS EM %\n")
print(preenchimento, n = Inf, width = Inf)

cat("\nAGRAVO × CLASSIFICAÇÃO FINAL\n")
print(cruzamento, n = Inf, width = Inf)

cat("\nCONFERÊNCIA DOS ANOS DAS DATAS\n")
print(resumo_datas, n = Inf, width = Inf)

message(
  "Arquivo de 2025 importado e salvo. ",
  "Nenhum registro foi excluído."
)