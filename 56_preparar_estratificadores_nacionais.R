# ============================================================
# 56 — Preparar seis estratificadores nacionais
# Referência municipal de 2022
# Não utiliza casos ou taxas para definir os grupos.
# ============================================================

executar_etapa56 <- function() {
  
  library(dplyr)
  library(tibble)
  
  pasta <- "dados_tratados/integracao_nacional"
  
  arquivo <- file.path(
    pasta,
    "br_55_base_nacional_indicadores_2022_2025.rds"
  )
  
  if (!file.exists(arquivo)) {
    stop("Base da etapa 55 não encontrada.")
  }
  
  message("1/4 — Lendo a referência de 2022...")
  
  base <- readRDS(arquivo) |>
    as_tibble()
  
  obrigatorias <- c(
    "codigo_ibge", "ano", "quintil",
    "renda_pc_media_2022",
    "pct_medio_completo_superior_incompleto",
    "pct_superior_completo",
    "pct_sem_rede_agua",
    "pct_sem_rede_nem_septica",
    "pct_sem_coleta_lixo",
    "densidade_ibge_2022"
  )
  
  faltantes <- setdiff(obrigatorias, names(base))
  
  if (length(faltantes) > 0) {
    stop("Colunas ausentes: ", paste(faltantes, collapse = ", "))
  }
  
  referencia <- base |>
    filter(ano == 2022L) |>
    select(all_of(setdiff(obrigatorias, "ano"))) |>
    mutate(
      pct_25_mais_medio_completo_ou_superior_2022 =
        pct_medio_completo_superior_incompleto +
        pct_superior_completo
    )
  
  stopifnot(
    nrow(referencia) > 0,
    !anyNA(referencia$codigo_ibge),
    anyDuplicated(referencia$codigo_ibge) == 0L
  )
  
  especificacao <- tribble(
    ~estratificador, ~variavel, ~unidade, ~sentido,
    "Renda",
    "renda_pc_media_2022",
    "Reais por pessoa",
    "Q1 menor renda; Q5 maior renda",
    
    "Escolaridade",
    "pct_25_mais_medio_completo_ou_superior_2022",
    "%",
    "Q1 menor percentual; Q5 maior percentual",
    
    "Privação de água",
    "pct_sem_rede_agua",
    "%",
    "Q1 menor privação; Q5 maior privação",
    
    "Privação de esgotamento",
    "pct_sem_rede_nem_septica",
    "%",
    "Q1 menor privação; Q5 maior privação",
    
    "Privação de coleta de lixo",
    "pct_sem_coleta_lixo",
    "%",
    "Q1 menor privação; Q5 maior privação",
    
    "Densidade demográfica",
    "densidade_ibge_2022",
    "Habitantes/km²",
    "Q1 menor densidade; Q5 maior densidade"
  )
  
  message("2/4 — Conferindo distribuições e cortes...")
  
  resumos <- list()
  cortes_lista <- list()
  grupos_lista <- list()
  atribuicoes <- list()
  
  for (i in seq_len(nrow(especificacao))) {
    
    nome <- especificacao$estratificador[i]
    variavel <- especificacao$variavel[i]
    unidade <- especificacao$unidade[i]
    
    x <- referencia[[variavel]]
    
    if (!is.numeric(x)) {
      stop("Variável não numérica: ", variavel)
    }
    
    if (any(!is.na(x) & !is.finite(x))) {
      stop("Valor não finito em: ", variavel)
    }
    
    if (any(x < 0, na.rm = TRUE)) {
      stop("Valor negativo em: ", variavel)
    }
    
    if (unidade == "%" && any(x > 100, na.rm = TRUE)) {
      stop("Percentual acima de 100 em: ", variavel)
    }
    
    validos <- !is.na(x)
    valores <- x[validos]
    
    if (length(valores) == 0L) {
      stop("Nenhum valor disponível para: ", variavel)
    }
    
    quantis <- as.numeric(quantile(
      valores,
      probs = c(0, 0.20, 0.40, 0.60, 0.80, 1),
      type = 7,
      names = FALSE
    ))
    
    cortes_internos <- quantis[2:5]
    
    q <- rep(NA_integer_, length(x))
    situacao <- "Cinco grupos candidatos"
    
    if (nome == "Renda") {
      
      # Recupera a classificação previamente definida.
      q <- as.integer(as.character(referencia$quintil))
      
      stopifnot(
        all(is.na(q) | q %in% 1:5),
        identical(is.na(q), is.na(x))
      )
      
      # Verifica se valores iguais foram mantidos juntos.
      checagem_empates <- tibble(valor = x, grupo = q) |>
        filter(!is.na(valor)) |>
        group_by(valor) |>
        summarise(n_grupos = n_distinct(grupo), .groups = "drop")
      
      stopifnot(all(checagem_empates$n_grupos == 1L))
      
      situacao <- "Quintis anteriores preservados"
      
    } else if (
      length(unique(cortes_internos)) != 4L
    ) {
      
      # Não separar empates artificialmente.
      # A classificação permanece pendente para decisão.
      situacao <- "Cortes repetidos: grupos não atribuídos"
      
    } else {
      
      q[validos] <- as.integer(cut(
        valores,
        breaks = c(-Inf, cortes_internos, Inf),
        labels = FALSE,
        right = TRUE
      ))
      
      if (n_distinct(q[validos]) != 5L) {
        q[] <- NA_integer_
        situacao <- "Grupo vazio: classificação pendente"
      }
    }
    
    resumos[[nome]] <- tibble(
      estratificador = nome,
      municipios_com_valor = sum(validos),
      municipios_sem_valor = sum(!validos),
      valores_distintos = n_distinct(valores),
      municipios_com_zero = sum(valores == 0),
      minimo = min(valores),
      mediana = median(valores),
      maximo = max(valores),
      situacao = situacao
    )
    
    cortes_lista[[nome]] <- tibble(
      estratificador = nome,
      p20 = quantis[2],
      p40 = quantis[3],
      p60 = quantis[4],
      p80 = quantis[5]
    )
    
    atribuicoes[[nome]] <- tibble(
      codigo_ibge = referencia$codigo_ibge,
      estratificador = nome,
      valor_2022 = x,
      quintil = q,
      situacao = situacao
    )
    
    grupos_lista[[nome]] <- tibble(valor = x, quintil = q) |>
      filter(!is.na(quintil)) |>
      group_by(quintil) |>
      summarise(
        municipios = n(),
        menor_valor = min(valor),
        maior_valor = max(valor),
        .groups = "drop"
      ) |>
      mutate(estratificador = nome, .before = 1)
  }
  
  resumo <- bind_rows(resumos)
  cortes <- bind_rows(cortes_lista)
  grupos <- bind_rows(grupos_lista)
  atribuicao <- bind_rows(atribuicoes)
  
  message("3/4 — Conferindo cobertura das classificações...")
  
  controle <- atribuicao |>
    group_by(estratificador) |>
    summarise(
      municipios = n(),
      com_valor = sum(!is.na(valor_2022)),
      classificados = sum(!is.na(quintil)),
      com_valor_sem_grupo = sum(
        !is.na(valor_2022) & is.na(quintil)
      ),
      .groups = "drop"
    )
  
  stopifnot(
    nrow(atribuicao) == nrow(referencia) * 6L,
    anyDuplicated(
      atribuicao[c("codigo_ibge", "estratificador")]
    ) == 0L
  )
  
  message("4/4 — Salvando e relendo os resultados...")
  
  resultado <- list(
    especificacao = as.data.frame(especificacao),
    resumo = as.data.frame(resumo),
    cortes_candidatos = as.data.frame(cortes),
    grupos = as.data.frame(grupos),
    atribuicao_municipal = as.data.frame(atribuicao),
    controle = as.data.frame(controle),
    notas = c(
      "Referência: indicadores municipais de 2022.",
      "Cada município recebe o mesmo peso nos cortes.",
      "Quintis de renda anteriores preservados.",
      "Cortes das demais variáveis: quantis tipo 7.",
      "Valores no limite pertencem ao grupo inferior.",
      "Empates não são separados.",
      "Cortes repetidos ou grupos vazios deixam classificação pendente.",
      "Escolaridade: percentual de pessoas de 25 anos ou mais",
      "com ensino médio completo ou nível superior.",
      "Não representa escolaridade individual dos casos de dengue.",
      "Densidade não é tratada como escala de vulnerabilidade.",
      "Nenhuma taxa foi calculada ou utilizada na definição dos grupos.",
      "Base da etapa 55 preservada."
    )
  )
  
  saida <- file.path(
    pasta,
    "br_56_estratificadores_referencia_2022.rds"
  )
  
  saveRDS(resultado, saida, version = 2, compress = FALSE)
  stopifnot(identical(resultado, readRDS(saida)))
  
  cat("\nDISTRIBUIÇÃO DOS INDICADORES\n")
  print(resumo, n = Inf, width = Inf)
  
  cat("\nCORTES CANDIDATOS — REFERÊNCIA DE 2022\n")
  print(cortes, n = Inf, width = Inf)
  
  cat("\nTAMANHO E LIMITES OBSERVADOS DOS GRUPOS\n")
  print(grupos, n = Inf, width = Inf)
  
  cat("\nCONTROLE DE CLASSIFICAÇÃO\n")
  print(controle, n = Inf, width = Inf)
  
  message(
    "\nEtapa 56 concluída.",
    "\nDistribuições e grupos salvos e relidos.",
    "\nClassificações pendentes, se existentes, não foram forçadas.",
    "\nBase e taxas anteriores preservadas."
  )
  
  invisible(resultado)
}

estratificadores56 <- executar_etapa56()