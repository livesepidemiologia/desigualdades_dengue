# ============================================================
# 62 — Comparar padrões nacionais e regionais
# Brasil, 2022–2025 | Dois numeradores
#
# Comparação descritiva de Q1 e Q5.
# Não realiza testes de significância ou ajuste multivariável.
# Quintis nacionais de 2022 preservados.
# ============================================================

executar_etapa62 <- function() {
  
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
      "br_60_taxas_seis_estratificadores.rds",
      "br_61_taxas_regionais_seis_estratificadores.rds"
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
  
  # Tolerância apenas numérica, não epidemiológica.
  tolerancia <- 1e-8
  
  direcao <- function(diferenca) {
    case_when(
      is.na(diferenca) ~ "Não estimável",
      diferenca > tolerancia ~ "Q5 maior que Q1",
      diferenca < -tolerancia ~ "Q5 menor que Q1",
      TRUE ~ "Taxas iguais"
    )
  }
  
  message("1/4 — Lendo os resultados nacionais e regionais...")
  
  etapa60 <- readRDS(caminhos[1])
  etapa61 <- readRDS(caminhos[2])
  
  conferir_colunas(
    etapa60$taxas,
    c(
      "estratificador", "ano", "grupo_60",
      "municipios", "populacao_total",
      "taxa_atual_100mil", "taxa_10_12_100mil"
    ),
    "Etapa 60"
  )
  
  conferir_colunas(
    etapa61$taxas,
    c(
      "estratificador", "regiao", "ano", "quintil",
      "municipios", "populacao_total",
      "taxa_atual_100mil", "taxa_10_12_100mil"
    ),
    "Etapa 61"
  )
  
  nacional <- etapa60$taxas |>
    transmute(
      estratificador,
      local = "Brasil",
      ano,
      quintil = grupo_60,
      municipios,
      populacao_total,
      taxa_atual_100mil,
      taxa_10_12_100mil
    )
  
  regional <- etapa61$taxas |>
    transmute(
      estratificador,
      local = regiao,
      ano,
      quintil,
      municipios,
      populacao_total,
      taxa_atual_100mil,
      taxa_10_12_100mil
    )
  
  taxas <- bind_rows(nacional, regional)
  
  chaves <- c("estratificador", "local", "ano", "quintil")
  
  if (
    anyNA(taxas[chaves]) ||
    anyDuplicated(taxas[chaves]) ||
    nrow(taxas) != 720
  ) {
    stop("Estrutura inesperada nas combinações nacionais e regionais.")
  }
  
  if (
    anyNA(taxas$municipios) ||
    any(taxas$municipios < 0)
  ) {
    stop("Contagem de municípios inválida.")
  }
  
  vazios <- taxas$municipios == 0
  presentes <- !vazios
  
  for (coluna in c("taxa_atual_100mil", "taxa_10_12_100mil")) {
    
    valores <- taxas[[coluna]]
    
    if (any(!is.na(valores[vazios]))) {
      stop("Grupo vazio com taxa preenchida: ", coluna)
    }
    
    if (any(
      is.na(valores[presentes]) |
      !is.finite(valores[presentes]) |
      valores[presentes] < 0
    )) {
      stop("Grupo com municípios e taxa inválida: ", coluna)
    }
  }
  
  message("2/4 — Comparando os extremos e as definições...")
  
  extremos <- taxas |>
    filter(quintil %in% c(1, 5)) |>
    tidyr::pivot_longer(
      cols = c(taxa_atual_100mil, taxa_10_12_100mil),
      names_to = "definicao",
      values_to = "taxa"
    ) |>
    mutate(
      definicao = if_else(
        definicao == "taxa_atual_100mil",
        "Atual",
        "Restrita_10_12"
      )
    ) |>
    tidyr::pivot_wider(
      id_cols = c(estratificador, local, ano, definicao),
      names_from = quintil,
      values_from = c(municipios, populacao_total, taxa),
      names_glue = "{.value}_q{quintil}"
    ) |>
    mutate(
      estimavel = municipios_q1 > 0 & municipios_q5 > 0,
      
      # Aqui usamos Q5 menos Q1; etapas anteriores usaram
      # Q1 menos Q5. Os nomes deixam explícita a orientação.
      diferenca_q5_menos_q1 = taxa_q5 - taxa_q1,
      
      razao_q5_sobre_q1 = if_else(
        estimavel & taxa_q1 > 0,
        taxa_q5 / taxa_q1,
        NA_real_
      ),
      
      direcao_extremos = direcao(diferenca_q5_menos_q1)
    )
  
  referencia_brasil <- extremos |>
    filter(local == "Brasil") |>
    transmute(
      estratificador,
      ano,
      definicao,
      direcao_brasil = direcao_extremos,
      diferenca_brasil_q5_menos_q1 = diferenca_q5_menos_q1
    )
  
  comparacao <- extremos |>
    filter(local != "Brasil") |>
    left_join(
      referencia_brasil,
      by = c("estratificador", "ano", "definicao")
    ) |>
    mutate(
      comparacao_com_brasil = case_when(
        !estimavel |
          direcao_brasil == "Não estimável" ~ "Não estimável",
        
        direcao_extremos == "Taxas iguais" |
          direcao_brasil == "Taxas iguais" ~ "Igualdade em um dos níveis",
        
        direcao_extremos == direcao_brasil ~ "Mesma direção",
        
        TRUE ~ "Direção oposta"
      )
    )
  
  resumo_anual <- comparacao |>
    group_by(estratificador, ano, definicao) |>
    summarise(
      direcao_brasil = first(direcao_brasil),
      regioes_estimaveis = sum(estimavel),
      mesma_direcao = sum(
        comparacao_com_brasil == "Mesma direção"
      ),
      direcao_oposta = sum(
        comparacao_com_brasil == "Direção oposta"
      ),
      igualdade = sum(
        comparacao_com_brasil == "Igualdade em um dos níveis"
      ),
      nao_estimaveis = sum(
        comparacao_com_brasil == "Não estimável"
      ),
      .groups = "drop"
    )
  
  # Consistência entre as duas definições no mesmo local e ano.
  comparacao_numeradores <- extremos |>
    select(
      estratificador, local, ano,
      definicao, direcao_extremos
    ) |>
    tidyr::pivot_wider(
      names_from = definicao,
      values_from = direcao_extremos
    ) |>
    mutate(
      concordancia = case_when(
        Atual == "Não estimável" |
          Restrita_10_12 == "Não estimável" ~ "Não estimável",
        
        Atual == Restrita_10_12 ~ "Mesma direção",
        
        Atual == "Taxas iguais" |
          Restrita_10_12 == "Taxas iguais" ~ "Igualdade em uma definição",
        
        TRUE ~ "Direções opostas"
      )
    )
  
  resumo_numeradores <- comparacao_numeradores |>
    count(estratificador, concordancia, name = "comparacoes_local_ano")
  
  # Frequência descritiva; os anos não são tratados como
  # observações independentes para inferência.
  persistencia <- comparacao |>
    group_by(estratificador, local, definicao) |>
    summarise(
      anos_estimaveis = sum(estimavel),
      anos_mesma_direcao_brasil = sum(
        comparacao_com_brasil == "Mesma direção"
      ),
      anos_direcao_oposta_brasil = sum(
        comparacao_com_brasil == "Direção oposta"
      ),
      anos_q5_maior_q1 = sum(
        direcao_extremos == "Q5 maior que Q1"
      ),
      anos_q5_menor_q1 = sum(
        direcao_extremos == "Q5 menor que Q1"
      ),
      menor_numero_municipios_extremos = min(
        municipios_q1, municipios_q5
      ),
      .groups = "drop"
    )
  
  if (
    nrow(extremos) != 288 ||
    nrow(comparacao) != 240 ||
    nrow(comparacao_numeradores) != 144
  ) {
    stop("Número inesperado de comparações.")
  }
  
  message("3/4 — Salvando e validando os resultados...")
  
  notas <- c(
    "Comparação descritiva dos extremos Q1 e Q5.",
    "Diferença calculada como Q5 menos Q1.",
    "Razão calculada como Q5 dividido por Q1.",
    "Q1 e Q5 representam menor e maior valor de cada indicador.",
    "Não representam a mesma direção de vulnerabilidade em todos os indicadores.",
    "Direção oposta não equivale a significância estatística.",
    "Comparar extremos não demonstra progressão entre os cinco quintis.",
    "Frequências por ano são descritivas; não são testes de independência.",
    "Grupos vazios permanecem não estimáveis.",
    "Tamanho municipal e população dos extremos acompanham os resultados.",
    "Não foram excluídos grupos pequenos.",
    "Zeros verificados e ressalvas de cobertura são os das etapas anteriores.",
    "Não foram alteradas bases, taxas ou classificações."
  )
  
  resultado <- list(
    extremos = as.data.frame(extremos),
    comparacao_brasil_regioes = as.data.frame(comparacao),
    resumo_anual = as.data.frame(resumo_anual),
    comparacao_numeradores = as.data.frame(comparacao_numeradores),
    resumo_numeradores = as.data.frame(resumo_numeradores),
    persistencia = as.data.frame(persistencia),
    orientacao = etapa60$orientacao,
    notas = notas
  )
  
  dir.create(pasta, recursive = TRUE, showWarnings = FALSE)
  dir.create(relatorios, recursive = TRUE, showWarnings = FALSE)
  
  destino <- file.path(
    pasta,
    "br_62_comparacao_padroes_nacionais_regionais.rds"
  )
  
  saveRDS(resultado, destino, version = 2, compress = FALSE)
  
  if (!identical(resultado, readRDS(destino))) {
    stop("Falha na validação do arquivo salvo.")
  }
  
  for (nome in c(
    "extremos", "comparacao_brasil_regioes", "resumo_anual",
    "comparacao_numeradores", "resumo_numeradores", "persistencia"
  )) {
    write.csv2(
      resultado[[nome]],
      file.path(relatorios, paste0("br_62_", nome, ".csv")),
      row.names = FALSE,
      na = "",
      fileEncoding = "UTF-8"
    )
  }
  
  writeLines(
    notas,
    file.path(pasta, "br_62_notas_metodologicas.txt")
  )
  
  message("4/4 — Exibindo as comparações...")
  
  cat("\nREGIÕES COM DIREÇÃO OPOSTA À NACIONAL — POR ANO\n")
  mostrar(
    resumo_anual |>
      arrange(estratificador, ano, definicao)
  )
  
  cat("\nCONCORDÂNCIA ENTRE OS DOIS NUMERADORES\n")
  mostrar(resumo_numeradores)
  
  cat("\nESGOTAMENTO — EXTREMOS NAS REGIÕES — REGRA ATUAL\n")
  mostrar(
    comparacao |>
      filter(
        estratificador == "Privação de esgotamento",
        definicao == "Atual"
      ) |>
      select(
        local, ano,
        municipios_q1, municipios_q5,
        taxa_q1, taxa_q5,
        direcao_extremos, comparacao_com_brasil
      ) |>
      arrange(local, ano)
  )
  
  message(
    "\nEtapa 62 concluída.",
    "\nComparações descritivas salvas e relidas.",
    "\nNenhuma base ou taxa anterior foi alterada."
  )
  
  invisible(resultado)
}

resultados62 <- executar_etapa62()