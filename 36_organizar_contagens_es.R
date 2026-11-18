# ============================================================
# 36 — Contagens municipais do Espírito Santo
# Comparar ano civil do diagnóstico e da notificação
# Entrada: arquivos sem cópias exatas da etapa 35
# Não integra ao SINAN e não calcula incidências.
# ============================================================

library(tidyverse)

executar_etapa36 <- function() {
  
  # 1. Localizar os arquivos -----------------------------------
  
  pasta_entrada <- "dados_tratados/dengue_es/sem_copias_exatas"
  pasta_saida <- "dados_tratados/dengue_es"
  pasta_relatorios <- "resultados/tabelas"
  
  nomes <- c(
    "dengue_2020_2022_sem_copias_exatas.rds",
    "DENGUE_2023_sem_copias_exatas.rds",
    "DENGUE_2024_sem_copias_exatas.rds"
  )
  
  arquivos <- file.path(pasta_entrada, nomes)
  arquivo_pop <- "dados_tratados/populacao_ms_2022_2025.rds"
  
  faltantes <- c(arquivos, arquivo_pop)
  faltantes <- faltantes[!file.exists(faltantes)]
  
  if (length(faltantes) > 0L) {
    stop(
      "Arquivos não encontrados:\n",
      paste(faltantes, collapse = "\n")
    )
  }
  
  dir.create(pasta_saida, recursive = TRUE, showWarnings = FALSE)
  dir.create(pasta_relatorios, recursive = TRUE, showWarnings = FALSE)
  
  limpar <- function(x) {
    x <- trimws(as.character(x))
    x[x %in% c("", "NA", "NULL")] <- NA_character_
    x
  }
  
  # Converter somente formatos explícitos.
  # Datas não reconhecidas permanecem ausentes na conversão.
  converter_data <- function(x) {
    
    x <- limpar(x)
    distintos <- unique(x)
    convertidos <- as.Date(rep(NA_character_, length(distintos)))
    
    formatos <- c(
      "%Y-%m-%d",
      "%d/%m/%Y",
      "%Y/%m/%d",
      "%d-%m-%Y"
    )
    
    padroes <- c(
      "^[0-9]{4}-[0-9]{2}-[0-9]{2}$",
      "^[0-9]{2}/[0-9]{2}/[0-9]{4}$",
      "^[0-9]{4}/[0-9]{2}/[0-9]{2}$",
      "^[0-9]{2}-[0-9]{2}-[0-9]{4}$"
    )
    
    for (i in seq_along(formatos)) {
      
      posicoes <- which(
        !is.na(distintos) &
          grepl(padroes[[i]], distintos)
      )
      
      if (length(posicoes) == 0L) next
      
      datas <- suppressWarnings(
        as.Date(distintos[posicoes], format = formatos[[i]])
      )
      
      validas <- !is.na(datas) &
        format(datas, formatos[[i]]) == distintos[posicoes]
      
      validas[is.na(validas)] <- FALSE
      
      convertidos[posicoes[validas]] <- datas[validas]
    }
    
    convertidos[match(x, distintos)]
  }
  
  # 2. Ler somente os campos necessários -----------------------
  
  message("1/5 — Lendo os arquivos estaduais...")
  
  campos <- c(
    "DATA_NOTIFICACAO",
    "DATA_DIAGNOSTICO",
    "UF_PACIENTE",
    "IBGE_CODE_PACIENTE",
    "C_CLASSIFIC"
  )
  
  bases <- vector("list", length(arquivos))
  
  for (i in seq_along(arquivos)) {
    
    dados <- readRDS(arquivos[[i]])
    
    if (!all(campos %in% names(dados))) {
      stop("Campos necessários ausentes em: ", nomes[[i]])
    }
    
    bases[[i]] <- dados |>
      select(all_of(campos)) |>
      mutate(
        across(everything(), limpar),
        arquivo_origem = nomes[[i]],
        linha_base_tratada = row_number()
      )
  }
  
  base <- bind_rows(bases)
  
  # Totais já conferidos na etapa 35.
  stopifnot(
    identical(
      vapply(bases, nrow, integer(1)),
      c(76160L, 191161L, 258250L)
    )
  )
  
  # 3. Validar códigos municipais -----------------------------
  
  message("2/5 — Validando a residência...")
  
  populacao <- readRDS(arquivo_pop)
  
  stopifnot("codigo_ibge" %in% names(populacao))
  
  municipios <- populacao |>
    transmute(codigo_ibge = limpar(codigo_ibge)) |>
    distinct()
  
  stopifnot(
    !anyNA(municipios$codigo_ibge),
    all(grepl("^[0-9]{7}$", municipios$codigo_ibge))
  )
  
  chaves <- bind_rows(
    municipios |>
      transmute(
        codigo_origem = codigo_ibge,
        codigo_ibge
      ),
    municipios |>
      transmute(
        codigo_origem = substr(codigo_ibge, 1, 6),
        codigo_ibge
      )
  )
  
  stopifnot(!anyDuplicated(chaves$codigo_origem))
  
  base <- base |>
    left_join(
      chaves,
      by = c("IBGE_CODE_PACIENTE" = "codigo_origem"),
      relationship = "many-to-one"
    ) |>
    mutate(
      codigo_uf = substr(codigo_ibge, 1, 2),
      uf_declarada = toupper(UF_PACIENTE),
      
      residencia_es = !is.na(codigo_ibge) &
        codigo_uf == "32",
      
      uf_declarada_es = uf_declarada %in% c("ES", "32"),
      
      pendencia_residencia = case_when(
        is.na(codigo_ibge) ~ "Código não validado",
        is.na(uf_declarada) ~ "UF declarada ausente",
        residencia_es & !uf_declarada_es ~
          "Código do ES com UF declarada diferente",
        !residencia_es & uf_declarada_es ~
          "Código de outra UF com UF declarada ES",
        TRUE ~ "Sem divergência quanto ao pertencimento ao ES"
      )
    )
  
  # O código municipal validado define a residência nesta tabela.
  # Discordâncias com a UF declarada permanecem sinalizadas.
  
  # 4. Organizar datas e classificação -------------------------
  
  message("3/5 — Organizando datas e classificações...")
  
  base <- base |>
    mutate(
      data_diagnostico = converter_data(DATA_DIAGNOSTICO),
      data_notificacao = converter_data(DATA_NOTIFICACAO),
      
      ano_diagnostico = as.integer(
        format(data_diagnostico, "%Y")
      ),
      
      ano_notificacao = as.integer(
        format(data_notificacao, "%Y")
      ),
      
      grupo_classificacao = case_when(
        C_CLASSIFIC %in% c("10", "11", "12") ~
          "Dengue — classificações 10 a 12",
        C_CLASSIFIC == "5" ~ "Descartado",
        C_CLASSIFIC == "13" ~ "Chikungunya",
        is.na(C_CLASSIFIC) ~ "Classificação ausente",
        TRUE ~ "Outro código — conferir"
      ),
      
      classificacao_10_12 = C_CLASSIFIC %in% c("10", "11", "12"),
      classificacao_ausente = is.na(C_CLASSIFIC),
      
      # Definição operacional provisória, explícita:
      # classificações 10–12 ou classificação ainda ausente.
      # Não corresponde a confirmação individual do caso.
      provavel_operacional =
        classificacao_10_12 | classificacao_ausente
    )
  
  classificacoes <- base |>
    count(
      arquivo_origem,
      C_CLASSIFIC,
      grupo_classificacao,
      name = "registros"
    )
  
  write_excel_csv2(
    classificacoes,
    file.path(pasta_relatorios, "es_36_classificacoes.csv")
  )
  
  if (any(base$grupo_classificacao == "Outro código — conferir")) {
    stop(
      "Há códigos de classificação não previstos. ",
      "Consulte es_36_classificacoes.csv."
    )
  }
  
  # Todas as linhas são preservadas na base de conferência.
  # Uma data válida no calendário não garante plausibilidade.
  
  datas_longas <- bind_rows(
    base |>
      transmute(
        arquivo_origem,
        referencia = "Diagnóstico",
        valor_original = DATA_DIAGNOSTICO,
        data = data_diagnostico,
        ano = ano_diagnostico
      ),
    base |>
      transmute(
        arquivo_origem,
        referencia = "Notificação",
        valor_original = DATA_NOTIFICACAO,
        data = data_notificacao,
        ano = ano_notificacao
      )
  ) |>
    mutate(
      situacao = case_when(
        is.na(valor_original) ~ "Ausente na origem",
        is.na(data) ~ "Data inválida ou formato não reconhecido",
        ano %in% 2022:2024 ~ "Data válida — ano de 2022 a 2024",
        TRUE ~ "Data válida — fora do recorte 2022 a 2024"
      )
    )
  
  resumo_datas <- datas_longas |>
    count(arquivo_origem, referencia, situacao, ano,
          name = "registros")
  
  pendencias_datas <- datas_longas |>
    filter(
      !is.na(valor_original),
      is.na(data)
    ) |>
    count(arquivo_origem, referencia, valor_original,
          name = "registros")
  
  resumo_residencia <- base |>
    count(
      arquivo_origem,
      residencia_es,
      pendencia_residencia,
      name = "registros"
    )
  
  # 5. Agregar cada referência temporal separadamente ----------
  
  message("4/5 — Comparando as contagens municipais...")
  
  agregar <- function(coluna_ano, rotulo) {
    
    base |>
      filter(
        residencia_es,
        .data[[coluna_ano]] %in% 2022:2024
      ) |>
      group_by(
        codigo_ibge,
        ano = .data[[coluna_ano]]
      ) |>
      summarise(
        registros = n(),
        classificacao_10_12 = sum(classificacao_10_12),
        classificacao_ausente = sum(classificacao_ausente),
        descartados = sum(C_CLASSIFIC == "5", na.rm = TRUE),
        chikungunya = sum(C_CLASSIFIC == "13", na.rm = TRUE),
        provaveis_operacional = sum(provavel_operacional),
        provaveis_com_pendencia_uf = sum(
          provavel_operacional &
            pendencia_residencia !=
            "Sem divergência quanto ao pertencimento ao ES"
        ),
        .groups = "drop"
      ) |>
      mutate(referencia_temporal = rotulo)
  }
  
  contagens <- bind_rows(
    agregar("ano_diagnostico", "Diagnóstico"),
    agregar("ano_notificacao", "Notificação")
  )
  
  stopifnot(
    all(
      contagens$registros ==
        contagens$classificacao_10_12 +
        contagens$classificacao_ausente +
        contagens$descartados +
        contagens$chikungunya
    ),
    all(
      contagens$provaveis_operacional ==
        contagens$classificacao_10_12 +
        contagens$classificacao_ausente
    )
  )
  
  diagnostico <- contagens |>
    filter(referencia_temporal == "Diagnóstico") |>
    select(
      codigo_ibge, ano,
      provaveis_diagnostico = provaveis_operacional
    )
  
  notificacao <- contagens |>
    filter(referencia_temporal == "Notificação") |>
    select(
      codigo_ibge, ano,
      provaveis_notificacao = provaveis_operacional
    )
  
  comparacao <- full_join(
    diagnostico,
    notificacao,
    by = c("codigo_ibge", "ano"),
    relationship = "one-to-one"
  ) |>
    mutate(
      # Sem linha permanece NA; não atribuímos zero.
      diferenca_diagnostico_menos_notificacao =
        provaveis_diagnostico - provaveis_notificacao
    )
  
  resumo_anual <- contagens |>
    group_by(referencia_temporal, ano) |>
    summarise(
      municipios_com_registros = n(),
      registros = sum(registros),
      classificacao_10_12 = sum(classificacao_10_12),
      classificacao_ausente = sum(classificacao_ausente),
      provaveis_operacional = sum(provaveis_operacional),
      provaveis_com_pendencia_uf =
        sum(provaveis_com_pendencia_uf),
      .groups = "drop"
    )
  
  # Avalia deslocamentos de ano nas mesmas linhas,
  # incluindo entradas e saídas do recorte temporal.
  transicao_anos <- base |>
    filter(
      residencia_es,
      provavel_operacional,
      ano_diagnostico %in% 2022:2024 |
        ano_notificacao %in% 2022:2024
    ) |>
    count(
      ano_diagnostico,
      ano_notificacao,
      name = "registros"
    )
  
  # 6. Salvar --------------------------------------------------
  
  message("5/5 — Salvando as bases e os relatórios...")
  
  saveRDS(
    base,
    file.path(pasta_saida, "es_36_base_classificada_conferencia.rds")
  )
  
  saveRDS(
    contagens,
    file.path(pasta_saida, "es_36_contagens_municipais_duas_datas.rds")
  )
  
  relatorios <- list(
    es_36_contagens_municipais = contagens,
    es_36_comparacao_municipal_datas = comparacao,
    es_36_resumo_anual = resumo_anual,
    es_36_transicao_anos = transicao_anos,
    es_36_resumo_datas = resumo_datas,
    es_36_datas_nao_convertidas = pendencias_datas,
    es_36_resumo_residencia = resumo_residencia
  )
  
  for (nome in names(relatorios)) {
    write_excel_csv2(
      relatorios[[nome]],
      file.path(pasta_relatorios, paste0(nome, ".csv"))
    )
  }
  
  writeLines(
    c(
      "ETAPA 36 — CONTAGENS ESTADUAIS SEPARADAS",
      paste("Processamento:", Sys.Date()),
      "Entradas: arquivos sem as quatro cópias exatas da etapa 35.",
      "Recorte das contagens: anos civis de 2022 a 2024.",
      "O arquivo 2020–2022 não foi integralmente atribuído a 2022.",
      "Ano do diagnóstico e ano da notificação analisados separadamente.",
      "DATA_DIAGNOSTICO não foi reinterpretada como início dos sintomas.",
      "Residência: código municipal validado com prefixo 32.",
      "Discordâncias com a UF declarada permanecem sinalizadas.",
      "Prováveis operacionais: classificações 10, 11, 12 ou ausente.",
      "Classificações ausentes apresentadas separadamente.",
      "Códigos 5 e 13 não entram nos prováveis operacionais.",
      "Sem registro municipal não foi convertido em zero.",
      "Contagens refletem os arquivos disponíveis, sem certificar cobertura.",
      "Não houve integração ao SINAN ou deduplicação entre fontes.",
      "Não foram calculadas incidências.",
      "Referências documentais:",
      paste0(
        "https://app.wiki.saude.es.gov.br/vigilancia/esusvs/",
        "dengue-_instrurivo.pdf"
      ),
      paste0(
        "https://app.wiki.saude.es.gov.br/vigilancia/esusvs/",
        "ficha_de_investiga%C3%A7%C3%A3o_dengue.pdf"
      )
    ),
    file.path(pasta_saida, "es_36_notas_metodologicas.txt")
  )
  
  cat("\nRESUMO ANUAL — DUAS REFERÊNCIAS TEMPORAIS\n")
  print(resumo_anual, n = Inf, width = Inf)
  
  cat("\nTRANSIÇÃO ENTRE ANOS — PROVÁVEIS OPERACIONAIS DO ES\n")
  print(transicao_anos, n = Inf, width = Inf)
  
  cat("\nDATAS NÃO CONVERTIDAS\n")
  print(pendencias_datas, n = 20, width = Inf)
  
  message(
    "\nEtapa 36 concluída.",
    "\nContagens estaduais salvas separadamente.",
    "\nBase nacional preservada."
  )
}

executar_etapa36()