# ============================================================
# 14 — Baixar dengue de 2022 e conferir a estrutura
# ============================================================
# Nesta etapa:
# - preservar o ZIP original;
# - extrair o CSV;
# - ler apenas uma amostra como texto;
# - registrar as colunas disponíveis.
#
# Nenhum filtro de casos ou cálculo de incidência é aplicado.
# ============================================================

library(httr2)
library(tidyverse)

# 1. Preparar as pastas

pasta_brutos <- "dados_brutos/dengue"
pasta_extraidos <- file.path(pasta_brutos, "2022")
pasta_relatorios <- "resultados/tabelas"

for (pasta in c(
  pasta_brutos,
  pasta_extraidos,
  pasta_relatorios
)) {
  dir.create(
    pasta,
    recursive = TRUE,
    showWarnings = FALSE
  )
}

# 2. Definir a fonte oficial

url <- paste0(
  "https://s3.sa-east-1.amazonaws.com/",
  "ckan.saude.gov.br/SINAN/Dengue/csv/",
  "DENGBR22.csv.zip"
)

arquivo_zip <- file.path(
  pasta_brutos,
  "DENGBR22.csv.zip"
)

arquivo_fonte <- file.path(
  pasta_brutos,
  "DENGBR22_fonte.txt"
)

# 3. Baixar diretamente para o disco
# O arquivo pode demorar para baixar.
# Um download interrompido fica separado do ZIP definitivo.

if (!file.exists(arquivo_zip)) {
  
  message("Baixando o arquivo de dengue de 2022...")
  
  arquivo_temporario <- paste0(
    arquivo_zip,
    ".download"
  )
  
  resposta <- request(url) |>
    req_timeout(3600) |>
    req_retry(max_tries = 3) |>
    req_perform(path = arquivo_temporario)
  
  # Conferir se o conteúdo baixado pode ser aberto como ZIP.
  conteudo_zip <- unzip(
    arquivo_temporario,
    list = TRUE
  )
  
  if (nrow(conteudo_zip) == 0L) {
    stop("O download não contém arquivos válidos.")
  }
  
  movido <- file.rename(
    arquivo_temporario,
    arquivo_zip
  )
  
  if (!movido) {
    stop("Não foi possível salvar o ZIP definitivo.")
  }
  
  writeLines(
    c(
      "Fonte: Ministério da Saúde — Sinan/Dengue.",
      "Recurso: Dengue — 2022.",
      paste("URL:", url),
      paste(
        "Data e hora do download:",
        format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")
      ),
      paste(
        "MD5 local:",
        unname(tools::md5sum(arquivo_zip))
      ),
      paste(
        "Observação:",
        "o rótulo do arquivo não define, por si só,",
        "o ano de início dos sintomas de cada registro."
      )
    ),
    arquivo_fonte
  )
  
} else {
  
  message("Utilizando o ZIP já salvo.")
  
}

# 4. Identificar o CSV dentro do ZIP

conteudo_zip <- unzip(
  arquivo_zip,
  list = TRUE
)

cat("\nCONTEÚDO DO ZIP\n")
print(conteudo_zip, row.names = FALSE)

arquivos_csv <- conteudo_zip$Name[
  str_detect(
    conteudo_zip$Name,
    regex("\\.csv$", ignore_case = TRUE)
  )
]

if (length(arquivos_csv) != 1L) {
  stop(
    "Era esperado um único CSV. ",
    "Envie o conteúdo do ZIP mostrado acima."
  )
}

nome_csv <- arquivos_csv[[1]]

# Conferir se o caminho é relativo à pasta de extração.
if (
  str_detect(nome_csv, "^[/\\\\]|^[A-Za-z]:") ||
  any(str_split(nome_csv, "[/\\\\]")[[1]] == "..")
) {
  stop("O caminho do CSV precisa ser conferido.")
}

arquivo_csv <- file.path(
  pasta_extraidos,
  nome_csv
)

# 5. Extrair o CSV
# A extração é repetida para evitar reutilizar CSV incompleto.

message("Extraindo o CSV para o disco...")

unzip(
  arquivo_zip,
  files = nome_csv,
  exdir = pasta_extraidos,
  overwrite = TRUE
)

tamanho_esperado <- conteudo_zip$Length[
  match(nome_csv, conteudo_zip$Name)
]

if (
  !file.exists(arquivo_csv) ||
  file.info(arquivo_csv)$size != tamanho_esperado
) {
  stop("O CSV extraído está ausente ou incompleto.")
}

# 6. Ler somente 1.000 registros
# Todas as colunas são texto para preservar códigos e datas.
# O separador é detectado automaticamente pelo readr.

message("Lendo uma amostra para conferir a estrutura...")

amostra <- read_delim(
  file = arquivo_csv,
  delim = NULL,
  n_max = 1000,
  col_types = cols(.default = col_character()),
  locale = locale(encoding = "UTF-8"),
  name_repair = "minimal",
  trim_ws = TRUE,
  show_col_types = FALSE,
  progress = FALSE
)

if (
  nrow(amostra) == 0L ||
  ncol(amostra) <= 1L ||
  anyNA(names(amostra)) ||
  any(names(amostra) == "") ||
  anyDuplicated(names(amostra)) > 0L
) {
  stop("A estrutura do CSV precisa ser conferida.")
}

problemas <- problems(amostra)

write_excel_csv2(
  problemas,
  file.path(
    pasta_relatorios,
    "dengue_2022_problemas_leitura_amostra.csv"
  )
)

if (nrow(problemas) > 0L) {
  print(problemas, n = 20, width = Inf)
  stop("Há problemas na leitura da amostra.")
}

# 7. Registrar as colunas disponíveis
# Os valores dos registros não são incluídos neste relatório.

estrutura <- tibble(
  posicao = seq_along(amostra),
  coluna = names(amostra)
)

write_excel_csv2(
  estrutura,
  file.path(
    pasta_relatorios,
    "dengue_2022_estrutura.csv"
  )
)

# Procurar os campos necessários sem presumir sua existência.

campos_esperados <- c(
  "ID_AGRAVO",
  "DT_NOTIFIC",
  "NU_ANO",
  "DT_SIN_PRI",
  "ID_MN_RESI",
  "SG_UF",
  "CLASSI_FIN",
  "CRITERIO",
  "EVOLUCAO"
)

conferencia_campos <- tibble(
  campo = campos_esperados,
  presente = campos_esperados %in% toupper(names(amostra))
)

write_excel_csv2(
  conferencia_campos,
  file.path(
    pasta_relatorios,
    "dengue_2022_conferencia_campos.csv"
  )
)

# 8. Mostrar o resultado

cat("\nCOLUNAS DISPONÍVEIS\n")
print(estrutura, n = Inf, width = Inf)

cat("\nCONFERÊNCIA DOS CAMPOS\n")
print(conferencia_campos, n = Inf, width = Inf)

cat(
  "\nRegistros lidos na amostra:",
  nrow(amostra),
  "\nNúmero de colunas:",
  ncol(amostra),
  "\nTamanho do CSV em MB:",
  round(file.info(arquivo_csv)$size / 1024^2, 1),
  "\n"
)

message(
  "Arquivo de dengue de 2022 salvo e estrutura conferida. ",
  "A amostra não representa o total de casos."
)