# ============================================================
# 61 — Taxas regionais pelos seis estratificadores
# Cenário A, 2022–2025
#
# Conjunto ampliado da etapa 59.
# Quintis nacionais de 2022 preservados.
# Grupos vazios: taxa NA, nunca zero.
# ============================================================

executar_etapa61 <- function() {
  
  pacotes <- c("dplyr", "tidyr", "tibble")
  
  faltantes <- pacotes[
    !vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)
  ]
  
  if (length(faltantes) > 0) {
    stop(
      "Instale os pacotes: ",
      paste(faltantes, collapse = ", ")
    )
  }
  
  suppressPackageStartupMessages(library(dplyr))
  
  pasta <- "dados_tratados/integracao_nacional"
  relatorios <- "resultados/tabelas"
  
  caminhos <- file.path(
    pasta,
    c(
      "br_59_sensibilidade_municipios_sem_registros.rds",
      "br_56_estratificadores_referencia_2022.rds",
      "br_60_taxas_seis_estratificadores.rds"
    )
  )
  
  if (any(!file.exists(caminhos))) {
    stop(
      "Arquivos não encontrados:\n",
      paste(caminhos[!file.exists(caminhos)], collapse = "\n")
    )
  }
  
  conferir_colunas <- function(x, colunas, nome) {
    ausentes <- setdiff(colunas, names(x))
    
    if (length(ausentes) > 0) {
      stop(
        nome, ": colunas ausentes: ",
        paste(ausentes, collapse = ", ")
      )
    }
  }
  
  mostrar <- function(x) {
    print(tibble::as_tibble(x), n = Inf, width = Inf)
  }
  
  message("1/5 — Lendo as bases...")
  
  etapa59 <- readRDS(caminhos[1])
  etapa56 <- readRDS(caminhos[2])
  etapa60 <- readRDS(caminhos[3])
  
  base <- etapa59$base
  grupos <- etapa56$atribuicao_municipal
  nacional <- etapa60$taxas
  
  conferir_colunas(
    base,
    c(
      "codigo_ibge", "ano", "populacao",
      "elegivel_sensibilidade_59",
      "casos_fonte_sensibilidade_59",
      "classificados_a", "zero_registros_atribuido_59"
    ),
    "Base da etapa 59"
  )
  
  conferir_colunas(
    grupos,
    c("codigo_ibge", "estratificador", "quintil"),
    "Grupos da etapa 56"
  )
  
  conferir_colunas(
    nacional,
    c(
      "estratificador", "ano", "grupo_60",
      "municipios", "populacao_total",
      "registros_atual", "registros_10_12"
    ),
    "Taxas da etapa 60"
  )
  
  estratificadores <- c(
    "Renda",
    "Escolaridade",
    "Privação de água",
    "Privação de esgotamento",
    "Privação de coleta de lixo",
    "Densidade demográfica"
  )
  
  regioes <- c(
    "Norte", "Nordeste", "Sudeste", "Sul", "Centro-Oeste"
  )
  
  grupos <- grupos |>
    transmute(
      codigo_ibge = as.character(codigo_ibge),
      estratificador,
      quintil
    )
  
  if (!setequal(unique(grupos$estratificador), estratificadores)) {
    stop("Os seis estratificadores esperados não foram encontrados.")
  }
  
  if (
    anyNA(grupos$codigo_ibge) ||
    anyNA(grupos$estratificador) ||
    anyDuplicated(grupos[c("codigo_ibge", "estratificador")])
  ) {
    stop("Chaves inválidas ou duplicadas nas classificações.")
  }
  
  message("2/5 — Identificando as regiões e os numeradores...")
  
  analise <- base |>
    filter(elegivel_sensibilidade_59 %in% TRUE) |>
    mutate(
      codigo_ibge = as.character(codigo_ibge),
      
      prefixo_uf = substr(codigo_ibge, 1, 2),
      
      regiao = case_when(
        prefixo_uf %in% c(
          "11", "12", "13", "14", "15", "16", "17"
        ) ~ "Norte",
        
        prefixo_uf %in% c(
          "21", "22", "23", "24", "25",
          "26", "27", "28", "29"
        ) ~ "Nordeste",
        
        prefixo_uf %in% c(
          "31", "32", "33", "35"
        ) ~ "Sudeste",
        
        prefixo_uf %in% c(
          "41", "42", "43"
        ) ~ "Sul",
        
        prefixo_uf %in% c(
          "50", "51", "52", "53"
        ) ~ "Centro-Oeste",
        
        TRUE ~ NA_character_
      )
    )
  
  if (
    anyNA(analise$regiao) ||
    anyNA(analise$ano) ||
    anyDuplicated(analise[c("codigo_ibge", "ano")])
  ) {
    stop("Região ausente ou chave município-ano inválida.")
  }
  
  if (!setequal(unique(analise$ano), 2022:2025)) {
    stop("Período diferente de 2022–2025.")
  }
  
  if (
    !is.numeric(analise$populacao) ||
    anyNA(analise$populacao) ||
    any(!is.finite(analise$populacao)) ||
    any(analise$populacao <= 0)
  ) {
    stop("População inválida.")
  }
  
  if (
    !is.numeric(analise$classificados_a) ||
    !is.numeric(analise$casos_fonte_sensibilidade_59) ||
    anyNA(analise$zero_registros_atribuido_59)
  ) {
    stop("Estrutura inválida dos numeradores ou dos zeros verificados.")
  }
  
  conflito <- with(
    analise,
    zero_registros_atribuido_59 &
      !is.na(classificados_a) &
      classificados_a != 0
  )
  
  if (any(conflito)) {
    stop("Ausência verificada com contagem classificada positiva.")
  }
  
  analise <- analise |>
    transmute(
      codigo_ibge,
      ano,
      regiao,
      populacao,
      zero_verificado = zero_registros_atribuido_59,
      
      casos_atual = as.numeric(
        casos_fonte_sensibilidade_59
      ),
      
      casos_restrito = if_else(
        zero_registros_atribuido_59,
        0,
        as.numeric(classificados_a)
      )
    )
  
  for (coluna in c("casos_atual", "casos_restrito")) {
    
    valores <- analise[[coluna]]
    
    if (any(
      is.na(valores) |
      !is.finite(valores) |
      valores < 0 |
      valores != floor(valores)
    )) {
      stop("Contagem inválida em: ", coluna)
    }
  }
  
  if (any(analise$casos_restrito > analise$casos_atual)) {
    stop("Classificações 10–12 excedem a regra atual.")
  }
  
  expandida <- analise |>
    left_join(
      grupos,
      by = "codigo_ibge",
      relationship = "many-to-many"
    )
  
  controle_grupos <- expandida |>
    group_by(codigo_ibge, ano) |>
    summarise(
      linhas = n(),
      indicadores = n_distinct(estratificador),
      grupo_invalido = any(
        is.na(quintil) | !quintil %in% 1:5
      ),
      .groups = "drop"
    )
  
  if (any(
    controle_grupos$linhas != 6 |
    controle_grupos$indicadores != 6 |
    controle_grupos$grupo_invalido
  )) {
    stop("Há município sem classificação válida nos seis indicadores.")
  }
  
  message("3/5 — Calculando as taxas regionais...")
  
  observadas <- expandida |>
    group_by(estratificador, regiao, ano, quintil) |>
    summarise(
      municipios = n(),
      populacao_total = sum(populacao),
      registros_atual = sum(casos_atual),
      registros_10_12 = sum(casos_restrito),
      municipios_zero_verificado = sum(zero_verificado),
      populacao_zero_verificado = sum(
        populacao[zero_verificado]
      ),
      .groups = "drop"
    )
  
  # Grade completa: 6 indicadores × 5 regiões × 4 anos × 5 grupos.
  grade <- tidyr::expand_grid(
    estratificador = estratificadores,
    regiao = regioes,
    ano = 2022:2025,
    quintil = 1:5
  )
  
  taxas <- grade |>
    left_join(
      observadas,
      by = c("estratificador", "regiao", "ano", "quintil")
    ) |>
    mutate(
      municipios = coalesce(municipios, 0L),
      grupo_vazio = municipios == 0L,
      
      taxa_atual_100mil =
        registros_atual / populacao_total * 100000,
      
      taxa_10_12_100mil =
        registros_10_12 / populacao_total * 100000,
      
      percentual_populacao_zero_verificado =
        100 * populacao_zero_verificado / populacao_total
    )
  
  # Nos grupos vazios, população, registros e taxas permanecem NA.
  if (
    nrow(taxas) != 600 ||
    any(!is.na(taxas$taxa_atual_100mil[taxas$grupo_vazio])) ||
    any(!is.na(taxas$taxa_10_12_100mil[taxas$grupo_vazio]))
  ) {
    stop("Falha na organização das combinações regionais.")
  }
  
  extremos <- taxas |>
    filter(quintil %in% c(1, 5)) |>
    select(
      estratificador, regiao, ano, quintil,
      municipios, populacao_total,
      taxa_atual_100mil, taxa_10_12_100mil
    ) |>
    tidyr::pivot_wider(
      names_from = quintil,
      values_from = c(
        municipios, populacao_total,
        taxa_atual_100mil, taxa_10_12_100mil
      ),
      names_glue = "{.value}_q{quintil}"
    ) |>
    mutate(
      ambos_extremos_presentes =
        municipios_q1 > 0 & municipios_q5 > 0,
      
      diferenca_atual_q1_menos_q5 =
        taxa_atual_100mil_q1 - taxa_atual_100mil_q5,
      
      razao_atual_q1_sobre_q5 = if_else(
        ambos_extremos_presentes &
          taxa_atual_100mil_q5 > 0,
        taxa_atual_100mil_q1 / taxa_atual_100mil_q5,
        NA_real_
      ),
      
      diferenca_restrita_q1_menos_q5 =
        taxa_10_12_100mil_q1 - taxa_10_12_100mil_q5,
      
      razao_restrita_q1_sobre_q5 = if_else(
        ambos_extremos_presentes &
          taxa_10_12_100mil_q5 > 0,
        taxa_10_12_100mil_q1 / taxa_10_12_100mil_q5,
        NA_real_
      )
    )
  
  message("4/5 — Reconciliando com os resultados nacionais...")
  
  conferencia <- observadas |>
    group_by(estratificador, ano, quintil) |>
    summarise(
      municipios_regional = sum(municipios),
      populacao_regional = sum(populacao_total),
      atual_regional = sum(registros_atual),
      restrita_regional = sum(registros_10_12),
      .groups = "drop"
    ) |>
    full_join(
      nacional |>
        transmute(
          estratificador,
          ano,
          quintil = grupo_60,
          municipios_nacional = municipios,
          populacao_nacional = populacao_total,
          atual_nacional = registros_atual,
          restrita_nacional = registros_10_12
        ),
      by = c("estratificador", "ano", "quintil")
    ) |>
    mutate(
      diferenca_municipios =
        municipios_regional - municipios_nacional,
      
      diferenca_populacao =
        populacao_regional - populacao_nacional,
      
      diferenca_atual =
        atual_regional - atual_nacional,
      
      diferenca_restrita =
        restrita_regional - restrita_nacional
    )
  
  diferencas <- conferencia |>
    select(
      diferenca_municipios,
      diferenca_populacao,
      diferenca_atual,
      diferenca_restrita
    )
  
  if (
    nrow(conferencia) != 120 ||
    anyNA(diferencas) ||
    any(abs(as.matrix(diferencas)) > 0.01)
  ) {
    stop("As contagens regionais não reconciliam com a etapa 60.")
  }
  
  vazios <- taxas |>
    filter(grupo_vazio) |>
    select(estratificador, regiao, ano, quintil, municipios)
  
  menores <- taxas |>
    filter(!grupo_vazio) |>
    arrange(municipios, populacao_total) |>
    select(
      estratificador, regiao, ano, quintil,
      municipios, populacao_total,
      registros_atual, taxa_atual_100mil
    ) |>
    slice_head(n = 20)
  
  notas <- c(
    "Etapa 61 — comparação descritiva dentro das regiões.",
    "Cenário A, ano civil da notificação, 2022–2025.",
    "Conjunto ampliado da etapa 59.",
    "Quintis nacionais de referência de 2022 preservados.",
    "Não foram construídos quintis específicos de cada região.",
    "Grupos sem municípios têm taxas NA, nunca zero.",
    "Zero verificado significa ausência de registros nos CSV consultados.",
    "Não comprova ausência de transmissão ou cobertura completa.",
    "Tamanho municipal e população dos grupos devem acompanhar a interpretação.",
    "Grupos pequenos não foram excluídos.",
    "Comparações regionais não equivalem a ajuste multivariável.",
    "Ressalvas de cobertura do ES e territoriais do DF e MT permanecem.",
    "Os mesmos registros aparecem nos seis estratificadores:",
    "não somar resultados entre estratificadores.",
    "Bases anteriores preservadas."
  )
  
  resultado <- list(
    taxas = as.data.frame(taxas),
    extremos = as.data.frame(extremos),
    conferencia = as.data.frame(conferencia),
    grupos_vazios = as.data.frame(vazios),
    menores_grupos = as.data.frame(menores),
    orientacao = etapa60$orientacao,
    notas = notas
  )
  
  dir.create(pasta, recursive = TRUE, showWarnings = FALSE)
  dir.create(relatorios, recursive = TRUE, showWarnings = FALSE)
  
  destino <- file.path(
    pasta,
    "br_61_taxas_regionais_seis_estratificadores.rds"
  )
  
  saveRDS(resultado, destino, version = 2, compress = FALSE)
  
  if (!identical(resultado, readRDS(destino))) {
    stop("Falha na validação do arquivo salvo.")
  }
  
  for (nome in c(
    "taxas", "extremos", "conferencia",
    "grupos_vazios", "menores_grupos"
  )) {
    write.csv2(
      resultado[[nome]],
      file.path(relatorios, paste0("br_61_", nome, ".csv")),
      row.names = FALSE,
      na = "",
      fileEncoding = "UTF-8"
    )
  }
  
  writeLines(
    notas,
    file.path(pasta, "br_61_notas_metodologicas.txt")
  )
  
  message("5/5 — Exibindo os resultados...")
  
  cat("\nMUNICÍPIOS POR REGIÃO E QUINTIL — REFERÊNCIA 2022\n")
  mostrar(
    taxas |>
      filter(ano == 2022) |>
      select(estratificador, regiao, quintil, municipios) |>
      tidyr::pivot_wider(
        names_from = quintil,
        values_from = municipios,
        names_prefix = "Q"
      )
  )
  
  cat("\nTAXAS REGIONAIS EM 2024 — REGRA ATUAL — POR 100 MIL\n")
  mostrar(
    taxas |>
      filter(ano == 2024) |>
      select(
        estratificador, regiao, quintil, taxa_atual_100mil
      ) |>
      tidyr::pivot_wider(
        names_from = quintil,
        values_from = taxa_atual_100mil,
        names_prefix = "Q"
      )
  )
  
  cat("\nVINTE MENORES GRUPOS MUNICÍPIO-ANO NÃO VAZIOS\n")
  mostrar(menores)
  
  cat("\nCONSERVAÇÃO — MAIOR DIFERENÇA ABSOLUTA\n")
  mostrar(
    conferencia |>
      summarise(
        municipios = max(abs(diferenca_municipios)),
        populacao = max(abs(diferenca_populacao)),
        regra_atual = max(abs(diferenca_atual)),
        classificacoes_10_12 = max(abs(diferenca_restrita))
      )
  )
  
  message(
    "\nEtapa 61 concluída.",
    "\nResultados de 2022–2025 salvos e relidos.",
    "\nGrupos vazios preservados como não estimáveis.",
    "\nContagens regionais reconciliadas com a etapa 60."
  )
  
  invisible(resultado)
}

resultados61 <- executar_etapa61()