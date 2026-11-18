library(tidyverse)
library(httr2)

# 1. Conferir a base de referência
arquivo_base <- paste0(
  "dados_tratados/",
  "base_municipal_2022_com_saneamento.rds"
)

if (!file.exists(arquivo_base)) {
  stop("Execute primeiro o script 07_integrar_esgoto.R.")
}

base_2022 <- readRDS(arquivo_base)

dir.create(
  "resultados/tabelas",
  recursive = TRUE,
  showWarnings = FALSE
)

# 2. Consultar cada ano, aproveitando os arquivos já baixados
anos <- c(2024L, 2025L)
bases <- vector("list", length(anos))

for (i in seq_along(anos)) {
  
  ano_consulta <- anos[[i]]
  
  arquivo_json <- paste0(
    "dados_brutos/ibge_populacao_",
    ano_consulta,
    ".json"
  )
  
  if (file.exists(arquivo_json)) {
    
    message("Lendo a consulta já salva de ", ano_consulta, "...")
    
    conteudo <- jsonlite::fromJSON(
      arquivo_json,
      simplifyVector = FALSE
    )
    
  } else {
    
    message("Consultando a população de ", ano_consulta, "...")
    
    consulta <- request(
      paste0(
        "https://servicodados.ibge.gov.br/api/v3/",
        "agregados/6579/periodos/",
        ano_consulta,
        "/variaveis/9324"
      )
    ) |>
      req_url_query(
        localidades = "N6[all]"
      ) |>
      req_timeout(180) |>
      req_retry(
        max_tries = 5,
        is_transient = function(resp) {
          resp_status(resp) %in% c(429, 500, 502, 503, 504)
        }
      )
    
    resposta <- req_perform(consulta)
    
    conteudo <- resp_body_json(
      resposta,
      simplifyVector = FALSE
    )
    
    writeBin(resp_body_raw(resposta), arquivo_json)
    
    writeLines(
      c(
        "Fonte: IBGE — Estimativas de população — tabela 6579",
        paste("Ano:", ano_consulta),
        paste("Consulta:", consulta$url),
        paste("Data de acesso:", Sys.Date())
      ),
      sub("\\.json$", "_fonte.txt", arquivo_json)
    )
  }
  
  stopifnot(
    length(conteudo) == 1L,
    length(conteudo[[1]]$resultados) == 1L
  )
  
  series <- conteudo[[1]]$resultados[[1]]$series
  
  # Preservar o valor original para identificar símbolos e ausências
  populacao_ano <- map_dfr(
    series,
    function(item) {
      
      valor_recebido <- item$serie[[as.character(ano_consulta)]]
      
      if (is.null(valor_recebido) || length(valor_recebido) == 0L) {
        valor_recebido <- NA_character_
      }
      
      stopifnot(length(valor_recebido) == 1L)
      
      tibble(
        codigo_ibge = as.character(item$localidade$id),
        municipio_uf = item$localidade$nome,
        ano = ano_consulta,
        valor_original = as.character(valor_recebido)
      )
    }
  ) |>
    mutate(
      valor_limpo = trimws(valor_original),
      
      # Aceitar somente uma contagem formada por dígitos.
      # Símbolos, ausências e outros formatos ficam pendentes.
      populacao = suppressWarnings(
        as.numeric(
          if_else(
            str_detect(valor_limpo, "^[0-9]+$"),
            valor_limpo,
            NA_character_
          )
        )
      ),
      
      pendencia = case_when(
        is.na(valor_original) ~ "Ano sem valor na resposta",
        is.na(populacao) ~ "Valor não numérico: conferir na fonte",
        !is.finite(populacao) ~ "Valor não finito: conferir",
        populacao <= 0 ~ "População não positiva: conferir",
        TRUE ~ NA_character_
      ),
      
      populacao_valida = is.na(pendencia)
    ) |>
    select(-valor_limpo)
  
  stopifnot(
    nrow(populacao_ano) > 0,
    !anyNA(populacao_ano$codigo_ibge),
    !anyDuplicated(populacao_ano$codigo_ibge),
    all(str_detect(populacao_ano$codigo_ibge, "^[0-9]{7}$"))
  )
  
  bases[[i]] <- populacao_ano
  
  # Salvar como base em conferência, preservando as pendências
  saveRDS(
    populacao_ano,
    paste0(
      "dados_tratados/populacao_municipal_",
      ano_consulta,
      "_em_conferencia.rds"
    )
  )
}

# 3. Reunir os anos
populacao_2024_2025 <- bind_rows(bases)

stopifnot(
  nrow(populacao_2024_2025) ==
    nrow(distinct(populacao_2024_2025, codigo_ibge, ano))
)

# 4. Separar as pendências para inspeção
pendencias_populacao <- populacao_2024_2025 |>
  filter(!populacao_valida) |>
  select(
    codigo_ibge,
    municipio_uf,
    ano,
    valor_original,
    pendencia
  )

write_excel_csv2(
  pendencias_populacao,
  "resultados/tabelas/populacao_valores_para_conferir.csv"
)

# 5. Comparar os códigos com 2022
diferencas <- map_dfr(
  anos,
  function(ano_comparacao) {
    
    atual <- populacao_2024_2025 |>
      filter(ano == ano_comparacao)
    
    novos <- atual |>
      anti_join(base_2022, by = "codigo_ibge") |>
      transmute(
        codigo_ibge,
        municipio_uf,
        ano = ano_comparacao,
        situacao = "Presente na consulta e ausente na base de 2022"
      )
    
    ausentes <- base_2022 |>
      anti_join(atual, by = "codigo_ibge") |>
      transmute(
        codigo_ibge,
        municipio_uf,
        ano = ano_comparacao,
        situacao = "Presente em 2022 e ausente na consulta"
      )
    
    bind_rows(novos, ausentes)
  }
)

write_excel_csv2(
  diferencas,
  "resultados/tabelas/diferencas_codigos_municipais_populacao.csv"
)

# 6. Salvar a base de conferência
saveRDS(
  populacao_2024_2025,
  "dados_tratados/populacao_2024_2025_em_conferencia.rds"
)

write_excel_csv2(
  populacao_2024_2025,
  "dados_tratados/populacao_2024_2025_em_conferencia.csv"
)

# 7. Mostrar o resumo sem apresentar soma incompleta como total
resumo_populacao <- populacao_2024_2025 |>
  group_by(ano) |>
  summarise(
    registros = n(),
    populacoes_validas = sum(populacao_valida),
    pendencias = sum(!populacao_valida),
    populacao_total = if (all(populacao_valida)) {
      sum(populacao)
    } else {
      NA_real_
    },
    .groups = "drop"
  )

cat("\nRESUMO POR ANO\n")
print(resumo_populacao, width = Inf)

cat("\nVALORES PENDENTES\n")
print(pendencias_populacao, n = Inf, width = Inf)

cat("\nDIFERENÇAS DE CÓDIGOS EM RELAÇÃO A 2022\n")
print(diferencas, n = Inf, width = Inf)

message(
  "Consultas salvas para conferência. ",
  "Ainda não foram integradas à base de análise."
)