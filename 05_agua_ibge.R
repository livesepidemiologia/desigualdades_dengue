library(tidyverse)
library(httr2)

# 1. Ler a base da etapa anterior
base <- readRDS(
  "dados_tratados/base_municipal_2022_com_lixo.rds"
)

# 2. Consultar a ligação à rede geral de água
message("Consultando o abastecimento de água no IBGE...")

consulta <- request(
  paste0(
    "https://servicodados.ibge.gov.br/api/v3/",
    "agregados/6803/periodos/2022/variaveis/381"
  )
) |>
  req_url_query(
    localidades = "N6[all]",
    classificacao = "1821[72129,72153]"
  ) |>
  req_timeout(180) |>
  req_retry(max_tries = 3)

resposta <- req_perform(consulta)

# 3. Salvar os dados originais e registrar a fonte
writeBin(
  resp_body_raw(resposta),
  "dados_brutos/ibge_agua_2022.json"
)

writeLines(
  c(
    "Fonte: IBGE — Censo Demográfico 2022 — tabela 6803",
    "Categorias: total e domicílios sem ligação à rede geral de água",
    paste("Consulta:", consulta$url),
    paste("Data de acesso:", Sys.Date())
  ),
  "dados_brutos/ibge_agua_2022_fonte.txt"
)

# 4. Organizar as categorias
conteudo <- resp_body_json(
  resposta,
  simplifyVector = FALSE
)

agua_longo <- map_dfr(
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
    # Converter apenas o símbolo "-" para zero.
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

# 5. Verificar categorias, duplicações e pendências
stopifnot(
  setequal(unique(agua_longo$categoria), c("72129", "72153")),
  nrow(agua_longo) ==
    nrow(distinct(agua_longo, codigo_ibge, categoria))
)

pendencias <- agua_longo |>
  filter(is.na(valor))

write_excel_csv2(
  pendencias,
  "resultados/tabelas/agua_valores_para_conferir.csv"
)

if (nrow(pendencias) > 0) {
  print(pendencias)
  stop("Há valores pendentes. Confira antes de continuar.")
}

agua_2022 <- agua_longo |>
  mutate(
    indicador = recode(
      categoria,
      "72129" = "domicilios_total_agua",
      "72153" = "domicilios_sem_rede_agua"
    )
  ) |>
  select(codigo_ibge, indicador, valor) |>
  pivot_wider(
    names_from = indicador,
    values_from = valor
  )

stopifnot(
  !anyNA(agua_2022),
  all(agua_2022$domicilios_total_agua > 0),
  all(agua_2022$domicilios_sem_rede_agua >= 0),
  all(
    agua_2022$domicilios_sem_rede_agua <=
      agua_2022$domicilios_total_agua
  ),
  setequal(base$codigo_ibge, agua_2022$codigo_ibge)
)

# 6. Calcular o percentual
agua_2022 <- agua_2022 |>
  mutate(
    pct_sem_rede_agua =
      100 * domicilios_sem_rede_agua / domicilios_total_agua,
    ano_referencia_agua = 2022L
  )

# 7. Integrar e salvar
base_com_agua <- base |>
  left_join(
    agua_2022,
    by = "codigo_ibge",
    relationship = "one-to-one"
  )

saveRDS(
  base_com_agua,
  "dados_tratados/base_municipal_2022_com_lixo_agua.rds"
)

write_excel_csv2(
  base_com_agua,
  "dados_tratados/base_municipal_2022_com_lixo_agua.csv"
)

# 8. Mostrar a conferência
print(
  base_com_agua |>
    select(municipio_uf, pct_sem_rede_agua) |>
    head()
)

cat("\nMunicípios integrados:", nrow(base_com_agua))
cat(
  "\nMunicípios sem informação de água:",
  sum(is.na(base_com_agua$pct_sem_rede_agua)),
  "\n"
)

message("Água integrada e base salva.")