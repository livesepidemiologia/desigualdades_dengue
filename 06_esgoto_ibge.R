library(tidyverse)
library(httr2)

# 1. Preparar pastas e conferir a base anterior
pastas <- c(
  "dados_brutos/esgoto_2022",
  "dados_tratados",
  "resultados/tabelas"
)

for (pasta in pastas) {
  dir.create(pasta, recursive = TRUE, showWarnings = FALSE)
}

arquivo_base <- paste0(
  "dados_tratados/",
  "base_municipal_2022_com_lixo_agua.rds"
)

if (!file.exists(arquivo_base)) {
  stop("Execute primeiro o script 05_agua_ibge.R.")
}

base <- readRDS(arquivo_base)

url_base <- paste0(
  "https://servicodados.ibge.gov.br/api/v3/",
  "agregados/6805"
)

# 2. Função de consulta com novas tentativas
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

# 3. Ler os metadados já salvos ou baixar
arquivo_meta <- "dados_brutos/ibge_esgoto_2022_metadados.json"

if (file.exists(arquivo_meta)) {
  message("Lendo os metadados já salvos...")
  
  meta <- jsonlite::fromJSON(
    arquivo_meta,
    simplifyVector = FALSE
  )
} else {
  message("Consultando os metadados no IBGE...")
  
  resposta_meta <- consultar(
    request(paste0(url_base, "/metadados"))
  )
  
  meta <- resp_body_json(
    resposta_meta,
    simplifyVector = FALSE
  )
  
  writeBin(resp_body_raw(resposta_meta), arquivo_meta)
}

stopifnot(
  length(meta$classificacoes) == 1L,
  "381" %in% map_chr(
    meta$variaveis,
    function(x) as.character(x$id)
  )
)

classe <- meta$classificacoes[[1]]
id_classificacao <- as.character(classe$id)

categorias <- map_dfr(
  classe$categorias,
  function(item) {
    tibble(
      categoria = as.character(item$id),
      descricao = item$nome
    )
  }
)

stopifnot(
  nrow(categorias) > 0,
  !anyDuplicated(categorias$categoria)
)

# 4. Baixar separadamente cada categoria
partes <- vector("list", nrow(categorias))

for (i in seq_len(nrow(categorias))) {
  
  codigo_categoria <- categorias$categoria[[i]]
  descricao_categoria <- categorias$descricao[[i]]
  
  arquivo_categoria <- file.path(
    "dados_brutos/esgoto_2022",
    paste0("categoria_", codigo_categoria, ".json")
  )
  
  message(
    "[", i, "/", nrow(categorias), "] ",
    descricao_categoria
  )
  
  if (file.exists(arquivo_categoria)) {
    
    message("  Usando a categoria já salva.")
    
    conteudo <- jsonlite::fromJSON(
      arquivo_categoria,
      simplifyVector = FALSE
    )
    
  } else {
    
    consulta <- request(
      paste0(url_base, "/periodos/2022/variaveis/381")
    ) |>
      req_url_query(
        localidades = "N6[all]",
        classificacao = paste0(
          id_classificacao,
          "[", codigo_categoria, "]"
        )
      )
    
    resposta <- tryCatch(
      consultar(consulta),
      error = function(e) {
        stop(
          "Falha ao consultar a categoria ",
          codigo_categoria, ": ", descricao_categoria,
          "\nDetalhe: ", conditionMessage(e),
          "\nAs categorias anteriores foram preservadas.",
          "\nExecute este mesmo script novamente para retomar.",
          call. = FALSE
        )
      }
    )
    
    conteudo <- resp_body_json(
      resposta,
      simplifyVector = FALSE
    )
  }
  
  # Conferir se a resposta corresponde à categoria solicitada
  stopifnot(
    length(conteudo) == 1L,
    length(conteudo[[1]]$resultados) == 1L
  )
  
  resultado <- conteudo[[1]]$resultados[[1]]
  
  categoria_recebida <- names(
    resultado$classificacoes[[1]]$categoria
  )
  
  stopifnot(
    identical(categoria_recebida, codigo_categoria)
  )
  
  parte <- map_dfr(
    resultado$series,
    function(item) {
      tibble(
        codigo_ibge = as.character(item$localidade$id),
        categoria = codigo_categoria,
        descricao = descricao_categoria,
        valor_original = as.character(item$serie[["2022"]])
      )
    }
  )
  
  stopifnot(
    nrow(parte) == nrow(base),
    !anyNA(parte$codigo_ibge),
    !anyDuplicated(parte$codigo_ibge),
    setequal(parte$codigo_ibge, base$codigo_ibge)
  )
  
  # Salvar a resposta somente após conferir sua estrutura
  if (!file.exists(arquivo_categoria)) {
    
    writeBin(
      resp_body_raw(resposta),
      arquivo_categoria
    )
    
    writeLines(
      c(
        "IBGE — Censo Demográfico 2022 — tabela 6805",
        paste("Categoria:", codigo_categoria),
        paste("Descrição:", descricao_categoria),
        paste("Consulta:", consulta$url),
        paste("Data de acesso:", Sys.Date())
      ),
      sub("\\.json$", "_fonte.txt", arquivo_categoria)
    )
  }
  
  partes[[i]] <- parte
}

# 5. Reunir as categorias e converter os valores
esgoto_longo <- bind_rows(partes) |>
  mutate(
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

stopifnot(
  !anyNA(esgoto_longo$descricao),
  all(str_detect(esgoto_longo$codigo_ibge, "^[0-9]{7}$")),
  nrow(esgoto_longo) ==
    nrow(distinct(esgoto_longo, codigo_ibge, categoria)),
  all(esgoto_longo$valor >= 0, na.rm = TRUE)
)

# 6. Registrar pendências sem convertê-las em zero
pendencias_esgoto <- esgoto_longo |>
  filter(is.na(valor))

write_excel_csv2(
  pendencias_esgoto,
  "resultados/tabelas/esgoto_valores_para_conferir.csv"
)

# 7. Salvar os dados por categoria
saveRDS(
  esgoto_longo,
  "dados_tratados/esgoto_municipal_2022_categorias.rds"
)

write_excel_csv2(
  esgoto_longo,
  "dados_tratados/esgoto_municipal_2022_categorias.csv"
)

# 8. Mostrar a conferência
resumo_esgoto <- esgoto_longo |>
  group_by(categoria, descricao) |>
  summarise(
    municipios = n(),
    pendencias = sum(is.na(valor)),
    .groups = "drop"
  )

cat(
  "\nMunicípios:",
  n_distinct(esgoto_longo$codigo_ibge),
  "\nValores pendentes:",
  nrow(pendencias_esgoto),
  "\n\n"
)

print(resumo_esgoto, n = Inf, width = Inf)

if (nrow(pendencias_esgoto) == 0) {
  message("Dados de esgotamento baixados e salvos sem pendências.")
} else {
  message("Dados salvos. Existem valores pendentes de conferência.")
}