# ============================================================
# 37 — Conferência municipal do Espírito Santo
# Não exclui registros, não altera datas e não integra ao SINAN.
# ============================================================

library(tidyverse)

executar_etapa37 <- function() {
  
  # 1. Ler os resultados já preparados -------------------------
  
  arquivo_base <- paste0(
    "dados_tratados/dengue_es/",
    "es_36_base_classificada_conferencia.rds"
  )
  
  arquivo_contagens <- paste0(
    "dados_tratados/dengue_es/",
    "es_36_contagens_municipais_duas_datas.rds"
  )
  
  arquivo_pop <- "dados_tratados/populacao_ms_2022_2025.rds"
  pasta <- "resultados/tabelas"
  
  entradas <- c(arquivo_base, arquivo_contagens, arquivo_pop)
  
  if (!all(file.exists(entradas))) {
    stop(
      "Arquivos não encontrados:\n",
      paste(entradas[!file.exists(entradas)], collapse = "\n")
    )
  }
  
  dir.create(pasta, recursive = TRUE, showWarnings = FALSE)
  
  message("1/4 — Lendo as bases...")
  
  base <- as_tibble(readRDS(arquivo_base))
  contagens <- as_tibble(readRDS(arquivo_contagens))
  populacao <- as_tibble(readRDS(arquivo_pop))
  
  stopifnot(
    all(c(
      "codigo_ibge", "residencia_es", "provavel_operacional",
      "data_diagnostico", "data_notificacao",
      "ano_diagnostico", "ano_notificacao"
    ) %in% names(base)),
    
    all(c(
      "codigo_ibge", "ano", "referencia_temporal",
      "registros", "provaveis_operacional"
    ) %in% names(contagens)),
    
    all(c(
      "codigo_ibge", "ano", "municipio_fonte", "populacao"
    ) %in% names(populacao)),
    
    inherits(base$data_diagnostico, "Date"),
    inherits(base$data_notificacao, "Date")
  )
  
  # 2. Identificar municípios sem linha na contagem -------------
  
  message("2/4 — Conferindo a presença dos municípios...")
  
  municipios <- populacao |>
    mutate(codigo_ibge = as.character(codigo_ibge)) |>
    filter(
      substr(codigo_ibge, 1, 2) == "32",
      ano %in% 2022:2024
    ) |>
    transmute(
      codigo_ibge,
      ano = as.integer(ano),
      municipio = municipio_fonte,
      populacao
    )
  
  stopifnot(
    nrow(municipios) == 78L * 3L,
    !anyDuplicated(municipios[c("codigo_ibge", "ano")]),
    !anyDuplicated(
      contagens[c("codigo_ibge", "ano", "referencia_temporal")]
    )
  )
  
  grade <- bind_rows(
    municipios |> mutate(referencia_temporal = "Diagnóstico"),
    municipios |> mutate(referencia_temporal = "Notificação")
  )
  
  cobertura <- grade |>
    left_join(
      contagens,
      by = c("codigo_ibge", "ano", "referencia_temporal"),
      relationship = "one-to-one"
    ) |>
    mutate(
      tem_registro_no_arquivo = !is.na(registros)
    )
  
  sem_registros <- cobertura |>
    filter(!tem_registro_no_arquivo) |>
    select(
      codigo_ibge, municipio, ano,
      referencia_temporal, populacao
    )
  
  # Ausência de linha permanece NA.
  # Não equivale automaticamente a ausência de casos.
  
  diagnostico <- cobertura |>
    filter(referencia_temporal == "Diagnóstico") |>
    select(
      codigo_ibge, municipio, ano,
      provaveis_diagnostico = provaveis_operacional,
      tem_registro_diagnostico = tem_registro_no_arquivo
    )
  
  notificacao <- cobertura |>
    filter(referencia_temporal == "Notificação") |>
    select(
      codigo_ibge, ano,
      provaveis_notificacao = provaveis_operacional,
      tem_registro_notificacao = tem_registro_no_arquivo
    )
  
  comparacao <- diagnostico |>
    left_join(
      notificacao,
      by = c("codigo_ibge", "ano"),
      relationship = "one-to-one"
    ) |>
    mutate(
      diferenca = provaveis_diagnostico - provaveis_notificacao,
      
      percentual_sobre_notificacao =
        100 * diferenca /
        if_else(
          !is.na(provaveis_notificacao) &
            provaveis_notificacao > 0,
          as.numeric(provaveis_notificacao),
          NA_real_
        )
    ) |>
    arrange(desc(abs(diferenca)))
  
  # 3. Conferir intervalos e mudanças de ano --------------------
  
  message("3/4 — Conferindo as datas dos prováveis operacionais...")
  
  # Incluir registros cujo diagnóstico OU notificação
  # esteja no recorte. Assim, datas antigas não desaparecem
  # da conferência quando a notificação ocorreu em 2022–2024.
  avaliacao <- base |>
    filter(
      residencia_es,
      provavel_operacional,
      ano_diagnostico %in% 2022:2024 |
        ano_notificacao %in% 2022:2024
    ) |>
    mutate(
      intervalo_dias = as.numeric(
        data_notificacao - data_diagnostico
      ),
      
      faixa_intervalo = case_when(
        is.na(intervalo_dias) ~ "Sem duas datas disponíveis",
        intervalo_dias < 0 ~ "Notificação anterior ao diagnóstico",
        intervalo_dias == 0 ~ "Mesmo dia",
        intervalo_dias <= 7 ~ "1 a 7 dias",
        intervalo_dias <= 30 ~ "8 a 30 dias",
        intervalo_dias <= 90 ~ "31 a 90 dias",
        intervalo_dias <= 365 ~ "91 a 365 dias",
        TRUE ~ "Mais de 365 dias"
      ),
      
      # Marcadores de revisão, não regras de exclusão.
      diagnostico_anterior_2020 =
        !is.na(ano_diagnostico) & ano_diagnostico < 2020,
      
      intervalo_maior_365 =
        !is.na(intervalo_dias) & abs(intervalo_dias) > 365,
      
      notificacao_anterior =
        !is.na(intervalo_dias) & intervalo_dias < 0,
      
      falta_data =
        is.na(data_diagnostico) | is.na(data_notificacao),
      
      revisar_data =
        diagnostico_anterior_2020 |
        intervalo_maior_365 |
        notificacao_anterior |
        falta_data
    )
  
  resumo_intervalos <- avaliacao |>
    count(faixa_intervalo, name = "registros") |>
    mutate(
      percentual = round(100 * registros / sum(registros), 3)
    ) |>
    arrange(desc(registros))
  
  nomes_municipios <- municipios |>
    filter(ano == 2022L) |>
    select(codigo_ibge, municipio)
  
  pendencias_datas <- avaliacao |>
    filter(revisar_data) |>
    count(
      codigo_ibge,
      ano_diagnostico,
      ano_notificacao,
      faixa_intervalo,
      diagnostico_anterior_2020,
      intervalo_maior_365,
      notificacao_anterior,
      falta_data,
      name = "registros"
    ) |>
    left_join(
      nomes_municipios,
      by = "codigo_ibge",
      relationship = "many-to-one"
    ) |>
    relocate(municipio, .after = codigo_ibge) |>
    arrange(desc(registros))
  
  # Mudanças de ano entre datas disponíveis.
  # Inclui entradas e saídas do recorte.
  mudancas_municipais <- avaliacao |>
    filter(
      !is.na(ano_diagnostico),
      !is.na(ano_notificacao),
      ano_diagnostico != ano_notificacao
    ) |>
    count(
      codigo_ibge,
      ano_diagnostico,
      ano_notificacao,
      name = "registros"
    ) |>
    left_join(
      nomes_municipios,
      by = "codigo_ibge",
      relationship = "many-to-one"
    ) |>
    relocate(municipio, .after = codigo_ibge) |>
    arrange(desc(registros))
  
  stopifnot(
    sum(resumo_intervalos$registros) == nrow(avaliacao),
    sum(pendencias_datas$registros) ==
      sum(avaliacao$revisar_data)
  )
  
  # 4. Salvar e exibir -----------------------------------------
  
  message("4/4 — Salvando os relatórios...")
  
  relatorios <- list(
    es_37_cobertura_municipal = cobertura,
    es_37_municipios_sem_registros = sem_registros,
    es_37_comparacao_datas_municipal = comparacao,
    es_37_intervalos_datas = resumo_intervalos,
    es_37_datas_para_revisao = pendencias_datas,
    es_37_mudancas_ano_municipais = mudancas_municipais
  )
  
  for (nome in names(relatorios)) {
    write_excel_csv2(
      relatorios[[nome]],
      file.path(pasta, paste0(nome, ".csv"))
    )
  }
  
  writeLines(
    c(
      "ETAPA 37 — CONFERÊNCIA MUNICIPAL DO ES",
      paste("Processamento:", Sys.Date()),
      "Nenhuma data foi corrigida e nenhum registro foi excluído.",
      "Ausência de linha municipal permanece NA.",
      "Intervalo = data de notificação menos data de diagnóstico.",
      "Faixas de intervalo são categorias descritivas.",
      "Marcadores de revisão não constituem diagnóstico de erro.",
      "Diagnóstico anterior a 2020 é sinalizado para inspeção.",
      "Intervalo absoluto maior que 365 dias é sinalizado.",
      "Notificação anterior ao diagnóstico é sinalizada.",
      "Notificação anterior pode refletir investigação posterior.",
      "Comparação municipal utiliza anos civis.",
      "Percentual da diferença usa a contagem por notificação.",
      "Denominador zero ou ausente produz percentual NA.",
      "Sem integração ao SINAN e sem cálculo de incidência."
    ),
    file.path(pasta, "es_37_notas_conferencia.txt")
  )
  
  cat("\nMUNICÍPIOS SEM REGISTROS NO RECORTE\n")
  print(as_tibble(sem_registros), n = Inf, width = Inf)
  
  cat("\nINTERVALO ENTRE DIAGNÓSTICO E NOTIFICAÇÃO\n")
  print(as_tibble(resumo_intervalos), n = Inf, width = Inf)
  
  cat("\nMAIORES DIFERENÇAS MUNICIPAIS ENTRE AS DATAS\n")
  print(
    comparacao |>
      select(
        municipio, ano,
        provaveis_diagnostico,
        provaveis_notificacao,
        diferenca,
        percentual_sobre_notificacao
      ) |>
      slice_head(n = 15) |>
      as_tibble(),
    n = 15,
    width = Inf
  )
  
  cat("\nPRINCIPAIS GRUPOS COM DATAS PARA REVISÃO\n")
  print(
    as_tibble(pendencias_datas),
    n = 15,
    width = Inf
  )
  
  message(
    "\nEtapa 37 concluída.",
    "\nRelatórios salvos; bases anteriores preservadas."
  )
}

executar_etapa37()