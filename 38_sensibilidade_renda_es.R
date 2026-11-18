# ============================================================
# 38 — Sensibilidade das taxas por renda no Espírito Santo
#
# A: ano do diagnóstico
# B: ano da notificação
# C: ano do diagnóstico, retirando neste cenário os registros
#    com notificação mais de 365 dias depois do diagnóstico.
#
# Anos civis: 2022–2024.
# Quintis municipais de renda definidos dentro do ES.
# Nenhuma integração ao SINAN.
# ============================================================

library(tidyverse)

executar_etapa38 <- function() {
  
  pasta_es <- "dados_tratados/dengue_es"
  pasta_relatorios <- "resultados/tabelas"
  
  arquivos <- c(
    base = file.path(
      pasta_es, "es_36_base_classificada_conferencia.rds"
    ),
    contagens = file.path(
      pasta_es, "es_36_contagens_municipais_duas_datas.rds"
    ),
    populacao = "dados_tratados/populacao_ms_2022_2025.rds",
    contexto = "dados_tratados/base_municipal_2022_com_renda.rds"
  )
  
  if (!all(file.exists(arquivos))) {
    stop(
      "Arquivos não encontrados:\n",
      paste(arquivos[!file.exists(arquivos)], collapse = "\n")
    )
  }
  
  dir.create(pasta_es, recursive = TRUE, showWarnings = FALSE)
  dir.create(
    pasta_relatorios, recursive = TRUE, showWarnings = FALSE
  )
  
  message("1/5 — Lendo as bases...")
  
  base <- as_tibble(readRDS(arquivos[["base"]]))
  contagens <- as_tibble(readRDS(arquivos[["contagens"]]))
  populacao <- as_tibble(readRDS(arquivos[["populacao"]]))
  contexto <- as_tibble(readRDS(arquivos[["contexto"]]))
  
  stopifnot(
    all(c(
      "codigo_ibge", "residencia_es", "provavel_operacional",
      "ano_diagnostico", "data_diagnostico", "data_notificacao"
    ) %in% names(base)),
    all(c(
      "codigo_ibge", "ano", "referencia_temporal",
      "provaveis_operacional"
    ) %in% names(contagens)),
    all(c(
      "codigo_ibge", "ano", "populacao", "municipio_fonte"
    ) %in% names(populacao)),
    all(c(
      "codigo_ibge", "renda_pc_media_2022"
    ) %in% names(contexto))
  )
  
  # 1. População e renda ---------------------------------------
  
  pop_es <- populacao |>
    mutate(codigo_ibge = as.character(codigo_ibge)) |>
    filter(
      substr(codigo_ibge, 1, 2) == "32",
      ano %in% 2022:2024
    ) |>
    transmute(
      codigo_ibge,
      municipio = municipio_fonte,
      ano = as.integer(ano),
      populacao
    )
  
  renda_es <- contexto |>
    mutate(codigo_ibge = as.character(codigo_ibge)) |>
    filter(substr(codigo_ibge, 1, 2) == "32") |>
    select(codigo_ibge, renda_pc_media_2022)
  
  stopifnot(
    nrow(pop_es) == 234L,
    nrow(renda_es) == 78L,
    !anyDuplicated(pop_es[c("codigo_ibge", "ano")]),
    !anyDuplicated(renda_es$codigo_ibge),
    all(is.finite(pop_es$populacao)),
    all(pop_es$populacao > 0),
    all(is.finite(renda_es$renda_pc_media_2022)),
    all(renda_es$renda_pc_media_2022 >= 0),
    setequal(pop_es$codigo_ibge, renda_es$codigo_ibge)
  )
  
  message("2/5 — Definindo os quintis estaduais de renda...")
  
  # Quantis não ponderados: cada município conta uma vez.
  # Empates de renda não são separados artificialmente.
  cortes <- as.numeric(
    quantile(
      renda_es$renda_pc_media_2022,
      probs = seq(0, 1, 0.2),
      type = 7,
      names = FALSE
    )
  )
  
  if (anyDuplicated(cortes)) {
    stop("Há cortes de renda repetidos; revisar os agrupamentos.")
  }
  
  renda_es <- renda_es |>
    mutate(
      quintil = cut(
        renda_pc_media_2022,
        breaks = cortes,
        include.lowest = TRUE,
        labels = FALSE
      )
    )
  
  stopifnot(!anyNA(renda_es$quintil))
  
  resumo_quintis <- renda_es |>
    group_by(quintil) |>
    summarise(
      municipios = n(),
      menor_renda = min(renda_pc_media_2022),
      maior_renda = max(renda_pc_media_2022),
      .groups = "drop"
    )
  
  # 2. Construir os três cenários ------------------------------
  
  message("3/5 — Preparando os cenários...")
  
  diagnostico <- contagens |>
    filter(referencia_temporal == "Diagnóstico") |>
    transmute(
      codigo_ibge,
      ano,
      casos = provaveis_operacional
    )
  
  notificacao <- contagens |>
    filter(referencia_temporal == "Notificação") |>
    transmute(
      codigo_ibge,
      ano,
      casos = provaveis_operacional
    )
  
  # Apenas registros que entrariam na contagem por diagnóstico.
  # Parte dos 65 registros identificados anteriormente pode
  # ter diagnóstico fora de 2022–2024 e já não integrar A.
  retiradas <- base |>
    filter(
      residencia_es,
      provavel_operacional,
      ano_diagnostico %in% 2022:2024
    ) |>
    mutate(
      intervalo_dias = as.numeric(
        data_notificacao - data_diagnostico
      )
    ) |>
    filter(!is.na(intervalo_dias), intervalo_dias > 365) |>
    count(
      codigo_ibge,
      ano = ano_diagnostico,
      name = "retirados"
    )
  
  diagnostico_restrito <- diagnostico |>
    left_join(
      retiradas,
      by = c("codigo_ibge", "ano"),
      relationship = "one-to-one"
    ) |>
    mutate(
      retirados = coalesce(retirados, 0L),
      casos = casos - retirados
    )
  
  stopifnot(
    all(diagnostico_restrito$casos >= 0),
    sum(diagnostico$casos) -
      sum(diagnostico_restrito$casos) ==
      sum(retiradas$retirados)
  )
  
  cenarios <- bind_rows(
    diagnostico |>
      mutate(cenario = "A", retirados = 0L),
    
    notificacao |>
      mutate(cenario = "B", retirados = 0L),
    
    diagnostico_restrito |>
      mutate(cenario = "C")
  )
  
  stopifnot(
    !anyDuplicated(
      cenarios[c("codigo_ibge", "ano", "cenario")]
    )
  )
  
  referencia <- pop_es |>
    left_join(
      renda_es,
      by = "codigo_ibge",
      relationship = "many-to-one"
    )
  
  grade <- bind_rows(
    referencia |> mutate(cenario = "A"),
    referencia |> mutate(cenario = "B"),
    referencia |> mutate(cenario = "C")
  )
  
  municipal <- grade |>
    left_join(
      cenarios,
      by = c("codigo_ibge", "ano", "cenario"),
      relationship = "one-to-one"
    ) |>
    mutate(
      tem_contagem = !is.na(casos),
      taxa_registrada_100mil = 100000 * casos / populacao
    )
  
  # Mesmo conjunto de municípios em A, B e C dentro de cada ano.
  suporte <- municipal |>
    group_by(codigo_ibge, ano) |>
    summarise(
      suporte_comum = n() == 3L & all(tem_contagem),
      .groups = "drop"
    )
  
  municipal <- municipal |>
    left_join(
      suporte,
      by = c("codigo_ibge", "ano"),
      relationship = "many-to-one"
    )
  
  stopifnot(
    nrow(municipal) == 702L,
    !anyNA(municipal$quintil),
    all(is.na(
      municipal$taxa_registrada_100mil[!municipal$tem_contagem]
    ))
  )
  
  # 3. Taxas dos grupos ---------------------------------------
  
  message("4/5 — Calculando as taxas por quintil...")
  
  # Razão entre soma dos casos e soma das populações.
  # Não calcular média simples das taxas municipais.
  taxas <- municipal |>
    filter(suporte_comum) |>
    group_by(ano, cenario, quintil) |>
    summarise(
      municipios_incluidos = n(),
      casos_grupo = sum(casos),
      populacao_grupo = sum(populacao),
      registros_retirados = sum(retirados),
      .groups = "drop"
    ) |>
    mutate(
      taxa_100mil = 100000 * casos_grupo / populacao_grupo
    )
  
  stopifnot(nrow(taxas) == 45L)
  
  referencia_a <- taxas |>
    filter(cenario == "A") |>
    select(
      ano, quintil,
      taxa_a = taxa_100mil,
      populacao_a = populacao_grupo
    )
  
  comparacao <- taxas |>
    left_join(
      referencia_a,
      by = c("ano", "quintil"),
      relationship = "many-to-one"
    ) |>
    mutate(
      diferenca_taxa_vs_a = taxa_100mil - taxa_a,
      diferenca_percentual_vs_a =
        100 * diferenca_taxa_vs_a /
        if_else(taxa_a > 0, taxa_a, NA_real_)
    )
  
  stopifnot(
    all(comparacao$populacao_grupo == comparacao$populacao_a)
  )
  
  cobertura <- municipal |>
    group_by(ano, cenario) |>
    summarise(
      municipios_previstos = n(),
      municipios_incluidos = sum(suporte_comum),
      populacao_prevista = sum(populacao),
      populacao_incluida = sum(populacao[suporte_comum]),
      casos_no_suporte = sum(casos[suporte_comum]),
      retirados_no_suporte = sum(retirados[suporte_comum]),
      .groups = "drop"
    ) |>
    mutate(
      percentual_populacao_incluida =
        100 * populacao_incluida / populacao_prevista
    )
  
  ausencias <- municipal |>
    filter(!suporte_comum) |>
    select(
      codigo_ibge, municipio, ano, cenario,
      quintil, populacao, casos, tem_contagem
    )
  
  # 4. Salvar --------------------------------------------------
  
  message("5/5 — Salvando os resultados...")
  
  saveRDS(
    as.data.frame(municipal),
    file.path(pasta_es, "es_38_base_municipal_cenarios.rds"),
    version = 2
  )
  
  saveRDS(
    as.data.frame(taxas),
    file.path(pasta_es, "es_38_taxas_quintis_cenarios.rds"),
    version = 2
  )
  
  relatorios <- list(
    es_38_quintis_renda = resumo_quintis,
    es_38_base_municipal = municipal,
    es_38_taxas_quintis = taxas,
    es_38_comparacao_cenarios = comparacao,
    es_38_cobertura = cobertura,
    es_38_fora_suporte_comum = ausencias,
    es_38_registros_retirados_cenario_c = retiradas
  )
  
  for (nome in names(relatorios)) {
    write_excel_csv2(
      relatorios[[nome]],
      file.path(pasta_relatorios, paste0(nome, ".csv"))
    )
  }
  
  writeLines(
    c(
      "ETAPA 38 — SENSIBILIDADE POR RENDA NO ES",
      paste("Processamento:", Sys.Date()),
      "A: ano civil do diagnóstico.",
      "B: ano civil da notificação.",
      "C: diagnóstico, retirando intervalos positivos >365 dias.",
      "C é cenário de sensibilidade; não corrige a fonte.",
      "Ausência de classificação integra os prováveis operacionais.",
      "Quintis definidos nos 78 municípios do ES.",
      "Cortes fixos pela renda média domiciliar per capita de 2022.",
      "Quantis municipais não ponderados, método type=7.",
      "Estes quintis não equivalem aos quintis nacionais.",
      paste("Cortes:", paste(cortes, collapse = "; ")),
      "Taxas dos grupos = 100000 * soma(casos) / soma(populacao).",
      "Mesmo suporte municipal nos três cenários em cada ano.",
      "O suporte pode variar entre anos.",
      "Ausência de registros não foi transformada em zero.",
      "Presença de registros não certifica cobertura completa.",
      "Resultados descritivos; não estimam efeitos causais.",
      "ES permanece separado do SINAN."
    ),
    file.path(pasta_es, "es_38_notas_metodologicas.txt")
  )
  
  cat("\nQUINTIS ESTADUAIS DE RENDA\n")
  print(as_tibble(resumo_quintis), n = Inf, width = Inf)
  
  cat("\nCOBERTURA E CONTAGENS DOS CENÁRIOS\n")
  print(as_tibble(cobertura), n = Inf, width = Inf)
  
  cat("\nMUNICÍPIOS FORA DO SUPORTE COMUM\n")
  print(as_tibble(ausencias), n = Inf, width = Inf)
  
  cat("\nTAXAS POR QUINTIL E CENÁRIO\n")
  print(
    comparacao |>
      select(
        ano, cenario, quintil, municipios_incluidos,
        casos_grupo, taxa_100mil,
        diferenca_taxa_vs_a, diferenca_percentual_vs_a
      ) |>
      as_tibble(),
    n = Inf,
    width = Inf
  )
  
  message(
    "\nEtapa 38 concluída.",
    "\nTaxas por renda salvas; base nacional preservada."
  )
}

executar_etapa38()