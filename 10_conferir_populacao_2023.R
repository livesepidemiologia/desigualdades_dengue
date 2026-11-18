library(httr2)
library(readxl)
library(tidyverse)

# 1. Definir o arquivo oficial
url <- paste0(
  "https://ftp.ibge.gov.br/",
  "Informacoes_Gerais_e_Referencia/",
  "Relacao_da_Populacao_dos_Municipios_",
  "para_publicacao_no_DOU_em_2023/",
  "POP_TCU_2023_Municipios_POP2022_Malha2023.xls"
)

arquivo <- "dados_brutos/ibge_pop2022_malha2023.xls"

dir.create(
  "dados_brutos",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "resultados/tabelas",
  recursive = TRUE,
  showWarnings = FALSE
)

# 2. Baixar somente se o arquivo ainda não estiver salvo
if (!file.exists(arquivo)) {
  
  message("Baixando o arquivo oficial do IBGE...")
  
  resposta <- request(url) |>
    req_timeout(180) |>
    req_retry(
      max_tries = 5,
      is_transient = function(resp) {
        resp_status(resp) %in% c(429, 500, 502, 503, 504)
      }
    ) |>
    req_perform()
  
  writeBin(resp_body_raw(resposta), arquivo)
  
  writeLines(
    c(
      "Fonte: IBGE — Relação da população publicada para 2023.",
      paste("URL:", url),
      paste("Data de acesso:", Sys.Date()),
      "Referência populacional: Censo Demográfico 2022.",
      "Referência territorial: malha de 2023.",
      "Não representa uma nova estimativa demográfica de 2023.",
      "Uso como denominador da análise ainda em avaliação."
    ),
    "dados_brutos/ibge_pop2022_malha2023_fonte.txt"
  )
  
} else {
  message("Usando o arquivo já salvo.")
}

# 3. Identificar as abas
abas <- excel_sheets(arquivo)

cat("\nABAS DO ARQUIVO\n")
print(abas)

# 4. Conferir a estrutura sem presumir a posição das colunas
# Ler como texto preserva códigos, notas e símbolos.
previas <- vector("list", length(abas))

for (i in seq_along(abas)) {
  
  previa <- read_excel(
    arquivo,
    sheet = abas[[i]],
    col_names = FALSE,
    col_types = "text",
    n_max = 15,
    .name_repair = "unique"
  )
  
  previas[[i]] <- previa
  
  cat("\nPRIMEIRAS LINHAS DA ABA:", abas[[i]], "\n")
  print(previa, n = 15, width = Inf)
  
  write_excel_csv2(
    previa,
    paste0(
      "resultados/tabelas/",
      "previa_populacao_2023_aba_",
      i,
      ".csv"
    )
  )
}

message(
  "Arquivo oficial salvo. ",
  "Estrutura disponível para conferência; ",
  "nenhum denominador foi integrado à base."
)