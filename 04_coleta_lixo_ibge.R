library(tidyverse)
library(httr2)

# 1. Ler a base da etapa anterior
base <- readRDS(
  "dados_tratados/base_municipal_2022.rds"
)

# 2. Consultar os domicílios por destino do lixo
message("Consultando a coleta de lixo no IBGE...")

consulta <- request(
  paste0(
    "https://servicodados.ibge.gov.br/api/v3/",
    "agregados/6892/periodos/2022/variaveis/381"
  )
) |>
  req_url_query(
    localidades = "N6[all]",
    classificacao = "67[10972,2520]"
  ) |>
  req_timeout(180) |>
  req_retry(max_tries = 3)

resposta <- req_perform(consulta)

# 3. Salvar os dados originais e a fonte
writeBin(
  resp_body_raw(resposta),
  "dados_brutos/ibge_lixo_2022.json"
)

writeLines(
  c(
    "Fonte: IBGE — Censo Demográfico 2022 — tabela 6892",
    "Categorias: total de domicílios e lixo coletado",
    paste("Consulta:", consulta$url),
    paste("Data de acesso:", Sys.Date())
  ),
  "dados_brutos/ibge_lixo_2022_fonte.txt"
)

# 4. Organizar as categorias
conteudo <- resp_body_json(
  resposta,
  simplifyVector = FALSE
)

lixo_longo <- map_dfr(
  conteudo[[1]]$resultados,
  function(resultado) {
    
    categoria <- names(
      resultado$classificacoes[[1]]$categoria
    )
    
    stopifnot(length(categoria) == 1L)
    
    map_dfr(resultado$series, function(item) {
      tibble(
        codigo_ibge = as.character(item$localidade$id),
        categoria = categoria,
        valor_original = as.character(item$serie[["2022"]])
      )
    })
  }
) |>
  mutate(
    # No SIDRA, "-" representa zero.
    # Outros valores não numéricos permanecem pendentes.
    valor = suppressWarnings(
      as.numeric(
        if_else(
          trimws(valor_original) == "-",
          "0",
          trimws(valor_original)
        )
      )
    )
  )

# 5. Conferir antes de calcular
stopifnot(
  setequal(unique(lixo_longo$categoria), c("10972", "2520")),
  nrow(lixo_longo) ==
    nrow(distinct(lixo_longo, codigo_ibge, categoria))
)

if (anyNA(lixo_longo$valor)) {
  print(filter(lixo_longo, is.na(valor)))
  stop("Há valores pendentes. Confira antes de continuar.")
}

lixo_2022 <- lixo_longo |>
  mutate(
    indicador = recode(
      categoria,
      "10972" = "domicilios_total",
      "2520" = "domicilios_lixo_coletado"
    )
  ) |>
  select(codigo_ibge, indicador, valor) |>
  pivot_wider(
    names_from = indicador,
    values_from = valor
  )

stopifnot(
  !anyNA(lixo_2022),
  all(lixo_2022$domicilios_total > 0),
  all(lixo_2022$domicilios_lixo_coletado >= 0),
  all(
    lixo_2022$domicilios_lixo_coletado <=
      lixo_2022$domicilios_total
  ),
  setequal(base$codigo_ibge, lixo_2022$codigo_ibge)
)

# 6. Calcular os percentuais
lixo_2022 <- lixo_2022 |>
  mutate(
    pct_lixo_coletado =
      100 * domicilios_lixo_coletado / domicilios_total,
    pct_sem_coleta_lixo = 100 - pct_lixo_coletado,
    ano_referencia_lixo = 2022L
  )

# 7. Integrar e salvar
base_com_lixo <- base |>
  left_join(
    lixo_2022,
    by = "codigo_ibge",
    relationship = "one-to-one"
  )

saveRDS(
  base_com_lixo,
  "dados_tratados/base_municipal_2022_com_lixo.rds"
)

write_excel_csv2(
  base_com_lixo,
  "dados_tratados/base_municipal_2022_com_lixo.csv"
)

# 8. Mostrar a conferência
print(
  base_com_lixo |>
    select(municipio_uf, pct_lixo_coletado, pct_sem_coleta_lixo) |>
    head()
)

cat("\nMunicípios integrados:", nrow(base_com_lixo))
cat(
  "\nMunicípios sem informação de coleta:",
  sum(is.na(base_com_lixo$pct_sem_coleta_lixo)),
  "\n"
)

message("Coleta de lixo integrada e base salva.")