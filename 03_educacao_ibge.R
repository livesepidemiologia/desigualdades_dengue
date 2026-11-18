library(tidyverse)
library(httr2)

# 1. Ler a população salva na etapa anterior
populacao_2022 <- readRDS(
  "dados_tratados/populacao_municipal_2022.rds"
)

# 2. Consultar a taxa de alfabetização no Censo 2022
message("Consultando os dados de alfabetização no IBGE...")

consulta <- request(
  paste0(
    "https://servicodados.ibge.gov.br/api/v3/",
    "agregados/9543/periodos/2022/variaveis/2513"
  )
) |>
  req_url_query(
    localidades = "N6[all]",
    classificacao = "2[6794]|86[95251]|287[100362]"
  ) |>
  req_timeout(180) |>
  req_retry(max_tries = 3)

resposta <- req_perform(consulta)

# 3. Preservar a resposta original e a fonte
writeBin(
  resp_body_raw(resposta),
  "dados_brutos/ibge_educacao_2022.json"
)

writeLines(
  c(
    "Fonte: IBGE — Censo Demográfico 2022 — tabela 9543",
    "Indicador consultado: taxa de alfabetização, 15 anos ou mais",
    paste("Consulta:", consulta$url),
    paste("Data de acesso:", Sys.Date())
  ),
  "dados_brutos/ibge_educacao_2022_fonte.txt"
)

# 4. Organizar os dados
conteudo <- resp_body_json(
  resposta,
  simplifyVector = FALSE
)

stopifnot(
  length(conteudo) == 1L,
  length(conteudo[[1]]$resultados) == 1L
)

series <- conteudo[[1]]$resultados[[1]]$series

educacao_2022 <- map_dfr(series, function(item) {
  tibble(
    codigo_ibge = as.character(item$localidade$id),
    taxa_alfabetizacao = as.numeric(item$serie[["2022"]])
  )
})

# 5. Conferir os valores e a correspondência dos municípios
stopifnot(
  !anyNA(educacao_2022$codigo_ibge),
  !anyDuplicated(educacao_2022$codigo_ibge),
  !anyNA(educacao_2022$taxa_alfabetizacao),
  all(educacao_2022$taxa_alfabetizacao >= 0),
  all(educacao_2022$taxa_alfabetizacao <= 100),
  setequal(
    populacao_2022$codigo_ibge,
    educacao_2022$codigo_ibge
  )
)

# 6. Calcular o complemento: taxa de analfabetismo (%)
educacao_2022 <- educacao_2022 |>
  mutate(
    taxa_analfabetismo = round(100 - taxa_alfabetizacao, 2),
    ano_referencia_educacao = 2022L
  )

# 7. Integrar à população
base_municipal_2022 <- populacao_2022 |>
  left_join(
    educacao_2022,
    by = "codigo_ibge",
    relationship = "one-to-one"
  )

# 8. Salvar a base integrada
saveRDS(
  base_municipal_2022,
  "dados_tratados/base_municipal_2022.rds"
)

write_excel_csv2(
  base_municipal_2022,
  "dados_tratados/base_municipal_2022.csv"
)

# 9. Mostrar a conferência
print(
  base_municipal_2022 |>
    select(codigo_ibge, municipio_uf, populacao, taxa_analfabetismo) |>
    head()
)

cat("\nMunicípios integrados:", nrow(base_municipal_2022))
cat(
  "\nMunicípios sem informação de analfabetismo:",
  sum(is.na(base_municipal_2022$taxa_analfabetismo)),
  "\n"
)

message("Educação integrada e base salva.")