library(tidyverse)
library(httr2)

# 1. Consultar a população municipal do Censo 2022
message("Consultando a população municipal no IBGE...")

consulta <- request(
  paste0(
    "https://servicodados.ibge.gov.br/api/v3/",
    "agregados/9514/periodos/2022/variaveis/93"
  )
) |>
  req_url_query(
    localidades = "N6[all]",
    classificacao = "2[6794]|287[100362]|286[113635]"
  ) |>
  req_timeout(180) |>
  req_retry(max_tries = 3)

resposta <- req_perform(consulta)

# 2. Preservar os dados originais e registrar a fonte
writeBin(
  resp_body_raw(resposta),
  "dados_brutos/ibge_populacao_2022.json"
)

writeLines(
  c(
    "Fonte: IBGE — Censo Demográfico 2022 — tabela 9514",
    paste("Consulta:", consulta$url),
    paste("Data de acesso:", Sys.Date())
  ),
  "dados_brutos/ibge_populacao_2022_fonte.txt"
)

# 3. Organizar a base municipal
conteudo <- resp_body_json(
  resposta,
  simplifyVector = FALSE
)

stopifnot(
  length(conteudo) == 1L,
  length(conteudo[[1]]$resultados) == 1L
)

series <- conteudo[[1]]$resultados[[1]]$series

populacao_2022 <- map_dfr(series, function(item) {
  tibble(
    codigo_ibge = as.character(item$localidade$id),
    municipio_uf = item$localidade$nome,
    ano = 2022L,
    populacao = as.numeric(item$serie[["2022"]])
  )
})

# 4. Verificar códigos, duplicações e valores
stopifnot(
  nrow(populacao_2022) > 0,
  !anyNA(populacao_2022$codigo_ibge),
  all(str_detect(populacao_2022$codigo_ibge, "^[0-9]{7}$")),
  !anyDuplicated(populacao_2022$codigo_ibge),
  !anyNA(populacao_2022$populacao),
  all(populacao_2022$populacao > 0)
)

# 5. Salvar para as próximas etapas
saveRDS(
  populacao_2022,
  "dados_tratados/populacao_municipal_2022.rds"
)

write_excel_csv2(
  populacao_2022,
  "dados_tratados/populacao_municipal_2022.csv"
)

# 6. Mostrar os resultados
print(head(populacao_2022))

cat("\nRegistros municipais:", nrow(populacao_2022))

cat(
  "\nPopulação total:",
  format(
    sum(populacao_2022$populacao),
    big.mark = ".",
    decimal.mark = ",",
    scientific = FALSE
  ),
  "\n"
)

message("População de 2022 baixada, conferida e salva.")