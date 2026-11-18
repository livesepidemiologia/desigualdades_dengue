# ============================================================
# 54 — Escolaridade e densidade municipal — Censo 2022
# Consulta dados oficiais e preserva respostas originais.
# Não altera a base nacional de dengue.
# ============================================================

executar_etapa54 <- function() {
  
  library(httr2)
  library(jsonlite)
  library(dplyr)
  library(tidyr)
  library(tibble)
  
  pasta_bruta <- "dados_brutos/ibge_indicadores_2022"
  pasta_tratada <- "dados_tratados"
  
  dir.create(pasta_bruta, recursive = TRUE, showWarnings = FALSE)
  dir.create(pasta_tratada, recursive = TRUE, showWarnings = FALSE)
  
  # Símbolos especiais permanecem identificados no valor original.
  converter_valor <- function(x) {
    x <- trimws(as.character(x))
    resultado <- rep(NA_real_, length(x))
    
    numerico <- !is.na(x) &
      grepl("^-?[0-9]+([.][0-9]+)?$", x)
    
    resultado[numerico] <- as.numeric(x[numerico])
    
    # Convenção do SIDRA: "-" representa zero absoluto.
    resultado[!is.na(x) & x == "-"] <- 0
    
    resultado
  }
  
  consultar <- function(tabela, variavel, filtro = NULL, nome) {
    
    url <- paste0(
      "https://servicodados.ibge.gov.br/api/v3/agregados/",
      tabela, "/periodos/2022/variaveis/", variavel
    )
    
    req <- request(url) |>
      req_url_query(localidades = "N6[all]")
    
    if (!is.null(filtro)) {
      req <- req_url_query(req, classificacao = filtro)
    }
    
    resposta <- req |>
      req_timeout(120) |>
      req_retry(max_tries = 4) |>
      req_perform()
    
    texto <- resp_body_string(resposta)
    objeto <- fromJSON(texto, simplifyVector = FALSE)
    
    if (
      length(objeto) != 1L ||
      is.null(objeto[[1]]$id) ||
      as.character(objeto[[1]]$id) != as.character(variavel) ||
      length(objeto[[1]]$resultados) != 1L
    ) {
      stop("Resposta inesperada na consulta: ", nome)
    }
    
    resultado <- objeto[[1]]$resultados[[1]]
    series <- resultado$series
    
    if (length(series) == 0L) {
      stop("Consulta sem séries municipais: ", nome)
    }
    
    dados <- bind_rows(lapply(series, function(s) {
      
      valor <- s$serie[["2022"]]
      
      if (is.null(valor)) {
        stop("Série sem o período 2022: ", nome)
      }
      
      tibble(
        codigo_ibge = as.character(s$localidade$id),
        municipio = as.character(s$localidade$nome),
        nivel = as.character(s$localidade$nivel$id),
        valor_original = as.character(valor)
      )
    })) |>
      mutate(valor = converter_valor(valor_original))
    
    stopifnot(
      all(dados$nivel == "N6"),
      all(grepl("^[0-9]{7}$", dados$codigo_ibge)),
      anyDuplicated(dados$codigo_ibge) == 0L
    )
    
    writeLines(
      texto,
      file.path(pasta_bruta, paste0(nome, ".json")),
      useBytes = TRUE
    )
    
    list(
      dados = dados,
      classificacoes = resultado$classificacoes,
      unidade = objeto[[1]]$unidade,
      url = resposta$url
    )
  }
  
  message("1/5 — Extraindo escolaridade: população de 25 anos ou mais...")
  
  categorias <- c(
    total_25_mais = "120704",
    sem_instrucao_fundamental_incompleto = "9493",
    fundamental_completo_medio_incompleto = "9494",
    medio_completo_superior_incompleto = "9495",
    superior_completo = "99713"
  )
  
  consultas <- list()
  partes <- list()
  
  for (nome in names(categorias)) {
    
    message("  Escolaridade: ", nome)
    
    filtro <- paste0(
      "1568[", categorias[[nome]], "]",
      "|58[108866]|2[6794]|86[95251]"
    )
    
    consulta <- consultar(
      tabela = "10061",
      variavel = "2667",
      filtro = filtro,
      nome = paste0("escolaridade_", nome)
    )
    
    # Confirma as categorias efetivamente retornadas pela API.
    esperado <- c(
      "1568" = categorias[[nome]],
      "58" = "108866",
      "2" = "6794",
      "86" = "95251"
    )
    
    for (id in names(esperado)) {
      
      encontrada <- Filter(
        function(x) as.character(x$id) == id,
        consulta$classificacoes
      )
      
      if (
        length(encontrada) != 1L ||
        !setequal(
          names(encontrada[[1]]$categoria),
          esperado[[id]]
        )
      ) {
        stop("Filtro não confirmado: ", nome, "; classificação ", id)
      }
    }
    
    partes[[nome]] <- consulta$dados |>
      mutate(indicador = nome)
    
    consultas[[nome]] <- consulta$url
  }
  
  escolaridade_longa <- bind_rows(partes)
  
  referencias <- partes[[1]]$codigo_ibge
  
  stopifnot(all(vapply(
    partes,
    function(x) setequal(x$codigo_ibge, referencias),
    logical(1)
  )))
  
  escolaridade <- escolaridade_longa |>
    select(codigo_ibge, indicador, valor) |>
    pivot_wider(
      names_from = indicador,
      values_from = valor
    ) |>
    left_join(
      partes[[1]] |> select(codigo_ibge, municipio),
      by = "codigo_ibge",
      relationship = "one-to-one"
    )
  
  message("2/5 — Calculando os percentuais e conferindo os totais...")
  
  niveis <- setdiff(names(categorias), "total_25_mais")
  
  for (nome in niveis) {
    
    escolaridade[[paste0("pct_", nome)]] <- ifelse(
      !is.na(escolaridade$total_25_mais) &
        escolaridade$total_25_mais > 0,
      100 * escolaridade[[nome]] / escolaridade$total_25_mais,
      NA_real_
    )
  }
  
  # Não usar na.rm = TRUE: dado ausente não deve desaparecer da soma.
  escolaridade$soma_niveis <- rowSums(
    as.data.frame(escolaridade[niveis]),
    na.rm = FALSE
  )
  
  escolaridade <- escolaridade |>
    mutate(
      diferenca_soma_menos_total = soma_niveis - total_25_mais,
      soma_percentuais = if_else(
        !is.na(total_25_mais) & total_25_mais > 0,
        100 * soma_niveis / total_25_mais,
        NA_real_
      ),
      flag_revisar_escolaridade =
        is.na(diferenca_soma_menos_total) |
        is.na(total_25_mais) |
        total_25_mais <= 0 |
        abs(diferenca_soma_menos_total) > 3
    )
  
  # Tolerância de 3 pessoas é apenas um alerta de conferência
  # para contagens publicadas arredondadas; não corrige valores.
  contagens <- as.matrix(escolaridade[c("total_25_mais", niveis)])
  stopifnot(all(is.na(contagens) | contagens >= 0))
  
  message("3/5 — Extraindo população, área e densidade...")
  
  variaveis <- c(
    populacao_censo_2022 = "93",
    area_km2_2022 = "6318",
    densidade_ibge_2022 = "614"
  )
  
  partes_territorio <- list()
  
  for (nome in names(variaveis)) {
    
    message("  Território: ", nome)
    
    consulta <- consultar(
      tabela = "4714",
      variavel = variaveis[[nome]],
      nome = nome
    )
    
    partes_territorio[[nome]] <- consulta$dados |>
      mutate(indicador = nome)
    
    consultas[[nome]] <- consulta$url
  }
  
  stopifnot(all(vapply(
    partes_territorio,
    function(x) setequal(x$codigo_ibge, referencias),
    logical(1)
  )))
  
  territorio_longo <- bind_rows(partes_territorio)
  
  territorio <- territorio_longo |>
    select(codigo_ibge, indicador, valor) |>
    pivot_wider(
      names_from = indicador,
      values_from = valor
    ) |>
    mutate(
      densidade_calculada_2022 = if_else(
        !is.na(area_km2_2022) & area_km2_2022 > 0,
        populacao_censo_2022 / area_km2_2022,
        NA_real_
      ),
      diferenca_densidade =
        densidade_calculada_2022 - densidade_ibge_2022
    )
  
  message("4/5 — Organizando e conferindo os indicadores municipais...")
  
  indicadores <- escolaridade |>
    full_join(
      territorio,
      by = "codigo_ibge",
      relationship = "one-to-one"
    ) |>
    mutate(ano_referencia = 2022L) |>
    arrange(codigo_ibge)
  
  stopifnot(
    nrow(indicadores) == length(referencias),
    anyDuplicated(indicadores$codigo_ibge) == 0L
  )
  
  resumo <- indicadores |>
    summarise(
      municipios = n(),
      sem_total_escolaridade = sum(is.na(total_25_mais)),
      escolaridade_para_revisao = sum(flag_revisar_escolaridade),
      sem_populacao_censo = sum(is.na(populacao_censo_2022)),
      sem_area = sum(is.na(area_km2_2022)),
      sem_densidade = sum(is.na(densidade_ibge_2022))
    )
  
  especiais <- bind_rows(
    escolaridade_longa |>
      mutate(fonte = "Escolaridade"),
    territorio_longo |>
      mutate(fonte = "Território")
  ) |>
    filter(is.na(valor)) |>
    count(fonte, indicador, valor_original, name = "municipios")
  
  message("5/5 — Salvando e relendo os resultados...")
  
  resultado <- list(
    indicadores = as.data.frame(indicadores),
    resumo = as.data.frame(resumo),
    valores_especiais = as.data.frame(especiais),
    urls = consultas,
    data_consulta = as.character(Sys.time()),
    notas = c(
      "Escolaridade: tabela 10061, variável 2667.",
      "Idade: 25 anos ou mais; sexo e cor ou raça: Total.",
      "Percentuais calculados sobre o total de pessoas de 25 anos ou mais.",
      "Resultados de escolaridade provenientes da amostra do Censo.",
      "População, área e densidade: tabela 4714, período 2022.",
      "Densidade publicada preservada; razão população/área para conferência.",
      "Símbolos especiais preservados nas respostas JSON.",
      "Nenhum dado ausente foi imputado.",
      "Nenhum quintil foi criado e nenhuma base de dengue foi modificada."
    )
  )
  
  saida <- file.path(
    pasta_tratada,
    "ibge_54_escolaridade_densidade_2022.rds"
  )
  
  saveRDS(resultado, saida, version = 2, compress = FALSE)
  stopifnot(identical(resultado, readRDS(saida)))
  
  cat("\nCOBERTURA DOS INDICADORES\n")
  print(resumo, width = Inf)
  
  cat("\nCONFERÊNCIA DOS PERCENTUAIS DE ESCOLARIDADE\n")
  print(
    indicadores |>
      select(
        codigo_ibge, municipio, total_25_mais,
        soma_niveis, diferenca_soma_menos_total,
        soma_percentuais, flag_revisar_escolaridade
      ) |>
      arrange(desc(abs(diferenca_soma_menos_total))) |>
      slice_head(n = 10),
    width = Inf
  )
  
  cat("\nMAIORES DIFERENÇAS NA CONFERÊNCIA DA DENSIDADE\n")
  print(
    indicadores |>
      select(
        codigo_ibge, municipio,
        populacao_censo_2022, area_km2_2022,
        densidade_ibge_2022, densidade_calculada_2022,
        diferenca_densidade
      ) |>
      arrange(desc(abs(diferenca_densidade))) |>
      slice_head(n = 10),
    width = Inf
  )
  
  cat("\nVALORES ESPECIAIS NÃO CONVERTIDOS EM NÚMERO\n")
  print(especiais, n = Inf, width = Inf)
  
  message(
    "\nEtapa 54 concluída.",
    "\nIndicadores salvos e RDS relido com sucesso.",
    "\nBase nacional de dengue preservada."
  )
  
  invisible(resultado)
}

indicadores54 <- executar_etapa54()