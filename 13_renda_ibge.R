library(tidyverse)
library(httr2)

# 1. Ler a base municipal
arquivo_base <- paste0(
  "dados_tratados/",
  "base_municipal_2022_com_saneamento.rds"
)

if (!file.exists(arquivo_base)) {
  stop("Base municipal não encontrada. Confira a etapa 07.")
}

base <- readRDS(arquivo_base)

# 2. Preparar a consulta
url_base <- paste0(
  "https://servicodados.ibge.gov.br/api/v3/",
  "agregados/10295"
)

consultar <- function(requisicao) {
  requisicao |>
    req_timeout(180) |>
    req_retry(
      max_tries = 5,
      is_transient = function(resp) {
        resp_status(resp) %in% c(429, 500, 502, 503, 504)
      }
    ) |>
    req_perform()
}

# 3. Consultar e preservar os metadados
message("Consultando os metadados de renda no IBGE...")

resposta_meta <- consultar(
  request(paste0(url_base, "/metadados"))
)

meta <- resp_body_json(
  resposta_meta,
  simplifyVector = FALSE
)

writeBin(
  resp_body_raw(resposta_meta),
  "dados_brutos/ibge_renda_2022_metadados.json"
)

variaveis <- map_dfr(
  meta$variaveis,
  function(item) {
    tibble(
      id = as.character(item$id),
      nome = item$nome,
      unidade = item$unidade
    )
  }
)

# Identificar a renda média domiciliar per capita.
# Excluir mediana, percentuais e coeficientes de variação.
variavel_renda <- variaveis |>
  filter(
    str_detect(str_to_lower(nome), "rendimento"),
    str_detect(str_to_lower(nome), "domiciliar"),
    str_detect(str_to_lower(nome), "per capita"),
    str_detect(str_to_lower(nome), "médio"),
    !str_detect(
      str_to_lower(nome),
      "mediano|coeficiente|percentual"
    )
  )

if (nrow(variavel_renda) != 1L) {
  print(variaveis, n = Inf, width = Inf)
  stop("Não foi possível identificar uma única variável de renda média.")
}

cat("\nVARIÁVEL SELECIONADA\n")
print(variavel_renda, width = Inf)

# 4. Selecionar explicitamente o Total de cada classificação
classificacoes <- map_chr(
  meta$classificacoes,
  function(item_classe) {
    
    categorias <- map_dfr(
      item_classe$categorias,
      function(item_categoria) {
        tibble(
          id = as.character(item_categoria$id),
          nome = item_categoria$nome
        )
      }
    )
    
    categoria_total <- categorias |>
      filter(str_to_lower(str_trim(nome)) == "total")
    
    if (nrow(categoria_total) != 1L) {
      print(categorias, n = Inf)
      stop(
        "Confira a categoria Total da classificação: ",
        item_classe$nome
      )
    }
    
    paste0(
      item_classe$id,
      "[", categoria_total$id[[1]], "]"
    )
  }
)

stopifnot(length(classificacoes) > 0L)

# 5. Baixar a renda municipal
message("Baixando a renda domiciliar per capita municipal...")

consulta <- request(
  paste0(
    url_base,
    "/periodos/2022/variaveis/",
    variavel_renda$id[[1]]
  )
) |>
  req_url_query(
    localidades = "N6[all]",
    classificacao = paste(classificacoes, collapse = "|")
  )

resposta <- consultar(consulta)

writeBin(
  resp_body_raw(resposta),
  "dados_brutos/ibge_renda_2022.json"
)

writeLines(
  c(
    "Fonte: IBGE — Censo Demográfico 2022 — tabela 10295",
    paste("Variável:", variavel_renda$nome[[1]]),
    paste("Unidade:", variavel_renda$unidade[[1]]),
    paste("Consulta:", consulta$url),
    paste("Data de acesso:", Sys.Date()),
    "Indicador contextual municipal com referência em 2022.",
    "Não representa atualização anual da renda entre 2022 e 2025."
  ),
  "dados_brutos/ibge_renda_2022_fonte.txt"
)

# 6. Organizar os dados
conteudo <- resp_body_json(
  resposta,
  simplifyVector = FALSE
)

stopifnot(
  length(conteudo) == 1L,
  length(conteudo[[1]]$resultados) == 1L
)

renda <- map_dfr(
  conteudo[[1]]$resultados[[1]]$series,
  function(item) {
    tibble(
      codigo_ibge = as.character(item$localidade$id),
      renda_valor_original = as.character(
        item$serie[["2022"]]
      )
    )
  }
) |>
  mutate(
    renda_pc_media_2022 = suppressWarnings(
      as.numeric(renda_valor_original)
    ),
    ano_referencia_renda = 2022L
  )

stopifnot(
  nrow(renda) > 0,
  !anyNA(renda$codigo_ibge),
  !anyDuplicated(renda$codigo_ibge),
  all(str_detect(renda$codigo_ibge, "^[0-9]{7}$"))
)

# 7. Registrar pendências e diferenças de cobertura
pendencias <- renda |>
  filter(
    is.na(renda_pc_media_2022) |
      !is.finite(renda_pc_media_2022) |
      renda_pc_media_2022 < 0
  )

sem_renda <- base |>
  select(codigo_ibge, municipio_uf) |>
  anti_join(renda, by = "codigo_ibge")

fora_da_base <- renda |>
  anti_join(base, by = "codigo_ibge")

write_excel_csv2(
  pendencias,
  "resultados/tabelas/renda_valores_para_conferir.csv"
)

write_excel_csv2(
  sem_renda,
  "resultados/tabelas/municipios_sem_registro_renda.csv"
)

write_excel_csv2(
  fora_da_base,
  "resultados/tabelas/renda_municipios_fora_da_base.csv"
)

if (
  nrow(pendencias) > 0 ||
  nrow(sem_renda) > 0 ||
  nrow(fora_da_base) > 0
) {
  print(pendencias, n = Inf, width = Inf)
  print(sem_renda, n = Inf, width = Inf)
  print(fora_da_base, n = Inf, width = Inf)
  
  stop("Há pendências de renda ou cobertura. Confira antes de integrar.")
}

# 8. Integrar à base
base_com_renda <- base |>
  select(
    -any_of(setdiff(names(renda), "codigo_ibge"))
  ) |>
  left_join(
    renda,
    by = "codigo_ibge",
    relationship = "one-to-one"
  )

stopifnot(
  nrow(base_com_renda) == nrow(base),
  !anyNA(base_com_renda$renda_pc_media_2022)
)

# 9. Salvar a base integrada
saveRDS(
  base_com_renda,
  "dados_tratados/base_municipal_2022_com_renda.rds"
)

write_excel_csv2(
  base_com_renda,
  "dados_tratados/base_municipal_2022_com_renda.csv"
)

# 10. Mostrar o resultado
print(
  base_com_renda |>
    select(
      codigo_ibge,
      municipio_uf,
      renda_pc_media_2022
    ) |>
    head(),
  width = Inf
)

cat("\nMunicípios integrados:", nrow(base_com_renda))
cat("\nValores pendentes:", nrow(pendencias), "\n")

message("Renda integrada e base salva.")