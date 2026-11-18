# ============================================================
# 57 — Auditar ausências de contagem municipal
# Brasil, 2022–2025 | Cenário A
# Não imputa zeros nem altera a base principal.
# ============================================================

executar_etapa57 <- function() {
  
  library(dplyr)
  library(tibble)
  
  pasta <- "dados_tratados/integracao_nacional"
  
  arquivo_base <- file.path(
    pasta,
    "br_55_base_nacional_indicadores_2022_2025.rds"
  )
  
  arquivo_origem <- file.path(
    pasta,
    "br_40_sinan_contagens_origem_notificacao.rds"
  )
  
  if (!all(file.exists(c(arquivo_base, arquivo_origem)))) {
    stop("Base da etapa 55 ou agregação original da etapa 40 ausente.")
  }
  
  message("1/5 — Lendo a base integrada e a agregação de origem...")
  
  base <- readRDS(arquivo_base) |>
    as_tibble()
  
  origem <- readRDS(arquivo_origem) |>
    as_tibble()
  
  stopifnot(
    all(c(
      "codigo_ibge", "ano", "municipio", "populacao",
      "casos_a", "quintil", "painel_fixo_a"
    ) %in% names(base)),
    all(c(
      "ano", "ID_MN_RESI", "registros",
      "provavel_operacional"
    ) %in% names(origem)),
    is.character(base$codigo_ibge),
    is.numeric(origem$registros),
    is.logical(origem$provavel_operacional),
    !anyNA(origem$registros),
    all(is.finite(origem$registros)),
    all(origem$registros >= 0),
    anyDuplicated(base[c("codigo_ibge", "ano")]) == 0L
  )
  
  base <- base |>
    filter(ano %in% 2022:2025)
  
  origem <- origem |>
    filter(ano %in% 2022:2025)
  
  # Dicionário construído a partir dos códigos municipais
  # já presentes na base nacional.
  mapa <- base |>
    distinct(codigo_ibge) |>
    mutate(codigo_seis = substr(codigo_ibge, 1, 6))
  
  stopifnot(
    !anyNA(mapa$codigo_ibge),
    all(grepl("^[0-9]{7}$", mapa$codigo_ibge)),
    anyDuplicated(mapa$codigo_seis) == 0L
  )
  
  # Mesma lista parcial de localidades do DF usada anteriormente.
  # Não ampliar automaticamente para todos os códigos iniciados em 53.
  localidades_df <- c(
    "539902", "539903", "539904", "539905", "539906",
    "539907", "539908", "539909", "539910", "539912",
    "539914", "539915", "539916", "539918", "539919",
    "539920", "539921", "539924", "539926", "539927"
  )
  
  message("2/5 — Rastreando códigos e registros na origem...")
  
  origem <- origem |>
    mutate(
      codigo_original = trimws(as.character(ID_MN_RESI)),
      codigo_original = na_if(codigo_original, "")
    ) |>
    left_join(
      mapa |>
        rename(codigo_direto = codigo_ibge),
      by = c("codigo_original" = "codigo_seis"),
      relationship = "many-to-one",
      na_matches = "never"
    ) |>
    mutate(
      codigo_ibge = case_when(
        !is.na(codigo_direto) ~ codigo_direto,
        codigo_original %in% mapa$codigo_ibge ~ codigo_original,
        codigo_original %in% localidades_df ~ "5300108",
        TRUE ~ NA_character_
      ),
      correspondencia = case_when(
        is.na(codigo_original) ~ "Residência ausente",
        codigo_original %in% localidades_df &
          is.na(codigo_direto) ~ "DF: agregação parcial",
        !is.na(codigo_ibge) ~ "Correspondência direta",
        TRUE ~ "Código sem correspondência"
      )
    )
  
  codigos_pendentes <- origem |>
    filter(is.na(codigo_ibge)) |>
    group_by(ano, codigo_original, correspondencia) |>
    summarise(
      registros_origem = sum(as.double(registros)),
      .groups = "drop"
    )
  
  rastreio <- origem |>
    filter(!is.na(codigo_ibge)) |>
    group_by(codigo_ibge, ano) |>
    summarise(
      registros_origem = sum(as.double(registros)),
      incluidos_origem = sum(
        as.double(registros[provavel_operacional %in% TRUE])
      ),
      excluidos_origem = sum(
        as.double(registros[provavel_operacional %in% FALSE])
      ),
      regra_indefinida_origem = sum(
        as.double(registros[is.na(provavel_operacional)])
      ),
      .groups = "drop"
    )
  
  stopifnot(
    all(
      rastreio$registros_origem ==
        rastreio$incluidos_origem +
        rastreio$excluidos_origem +
        rastreio$regra_indefinida_origem
    ),
    sum(rastreio$registros_origem) +
      sum(codigos_pendentes$registros_origem) ==
      sum(as.double(origem$registros))
  )
  
  message("3/5 — Classificando as ausências sem imputação...")
  
  auditoria <- base |>
    left_join(
      rastreio,
      by = c("codigo_ibge", "ano"),
      relationship = "one-to-one"
    ) |>
    mutate(
      uf_codigo = substr(codigo_ibge, 1, 2),
      regiao = case_when(
        substr(codigo_ibge, 1, 1) == "1" ~ "Norte",
        substr(codigo_ibge, 1, 1) == "2" ~ "Nordeste",
        substr(codigo_ibge, 1, 1) == "3" ~ "Sudeste",
        substr(codigo_ibge, 1, 1) == "4" ~ "Sul",
        substr(codigo_ibge, 1, 1) == "5" ~ "Centro-Oeste",
        TRUE ~ NA_character_
      ),
      populacao_auditavel =
        !is.na(populacao) &
        is.finite(populacao) &
        populacao > 0,
      tem_origem = !is.na(registros_origem),
      tem_contagem_integrada = !is.na(casos_a),
      diferenca_integrada_menos_origem =
        casos_a - incluidos_origem,
      
      situacao_contagem = case_when(
        tem_origem & regra_indefinida_origem > 0 ~
          "Regra de inclusão indefinida na origem",
        
        !tem_origem & tem_contagem_integrada ~
          "Contagem integrada sem origem localizada",
        
        tem_origem & tem_contagem_integrada &
          diferenca_integrada_menos_origem != 0 ~
          "Contagem divergente entre origem e base",
        
        tem_origem & !tem_contagem_integrada &
          incluidos_origem > 0 ~
          "Incluídos na origem, mas contagem integrada ausente",
        
        tem_origem & !tem_contagem_integrada &
          incluidos_origem == 0 ~
          "Há registros, mas nenhum incluído pela regra",
        
        !tem_origem & !tem_contagem_integrada ~
          "Sem registros na origem consultada",
        
        TRUE ~ "Contagem integrada reconciliada"
      ),
      
      ressalva_es = uf_codigo == "32"
    )
  
  # Todas as colunas anteriores devem permanecer idênticas.
  stopifnot(
    nrow(auditoria) == nrow(base),
    all(vapply(
      names(base),
      function(nome) identical(base[[nome]], auditoria[[nome]]),
      logical(1)
    ))
  )
  
  resumo <- auditoria |>
    group_by(ano, situacao_contagem) |>
    summarise(
      municipios = n(),
      municipios_com_populacao = sum(populacao_auditavel),
      populacao_com_denominador_valido =
        sum(populacao[populacao_auditavel]),
      .groups = "drop"
    )
  
  selecao <- auditoria |>
    group_by(ano, regiao, quintil) |>
    summarise(
      municipios_referencia = n(),
      sem_contagem = sum(!tem_contagem_integrada),
      sem_registro_origem = sum(!tem_origem),
      sem_populacao_valida = sum(!populacao_auditavel),
      no_painel_fixo = sum(painel_fixo_a %in% TRUE),
      populacao_disponivel =
        sum(populacao[populacao_auditavel]),
      populacao_sem_contagem = sum(
        populacao[
          populacao_auditavel & !tem_contagem_integrada
        ]
      ),
      .groups = "drop"
    ) |>
    mutate(
      percentual_sem_contagem =
        100 * sem_contagem / municipios_referencia,
      percentual_populacao_sem_contagem = if_else(
        populacao_disponivel > 0,
        100 * populacao_sem_contagem / populacao_disponivel,
        NA_real_
      )
    )
  
  problemas_integracao <- auditoria |>
    filter(
      !situacao_contagem %in% c(
        "Contagem integrada reconciliada",
        "Sem registros na origem consultada"
      )
    ) |>
    select(
      codigo_ibge, municipio, ano,
      casos_a, registros_origem, incluidos_origem,
      regra_indefinida_origem,
      diferenca_integrada_menos_origem,
      situacao_contagem
    )
  
  ausencias <- auditoria |>
    filter(!tem_contagem_integrada) |>
    select(
      codigo_ibge, municipio, ano, regiao, quintil,
      populacao, populacao_auditavel,
      registros_origem, incluidos_origem,
      situacao_contagem, ressalva_es
    )
  
  message("4/5 — Preparando o resumo nacional da seleção...")
  
  selecao_quintil <- selecao |>
    group_by(ano, quintil) |>
    summarise(
      municipios_referencia = sum(municipios_referencia),
      sem_contagem = sum(sem_contagem),
      sem_registro_origem = sum(sem_registro_origem),
      no_painel_fixo = sum(no_painel_fixo),
      populacao_disponivel = sum(populacao_disponivel),
      populacao_sem_contagem = sum(populacao_sem_contagem),
      .groups = "drop"
    ) |>
    mutate(
      percentual_sem_contagem =
        100 * sem_contagem / municipios_referencia,
      percentual_populacao_sem_contagem = if_else(
        populacao_disponivel > 0,
        100 * populacao_sem_contagem / populacao_disponivel,
        NA_real_
      )
    )
  
  message("5/5 — Salvando e relendo a auditoria...")
  
  resultado <- list(
    resumo = as.data.frame(resumo),
    selecao_regiao_quintil = as.data.frame(selecao),
    selecao_quintil = as.data.frame(selecao_quintil),
    problemas_integracao = as.data.frame(problemas_integracao),
    ausencias = as.data.frame(ausencias),
    codigos_pendentes = as.data.frame(codigos_pendentes),
    notas = c(
      "Origem consultada: agregação da etapa 40.",
      "Ano civil da notificação, 2022–2025.",
      "Esta auditoria não relê os CSV brutos.",
      "Ausência na origem não comprova ausência real de doença.",
      "Ausência na origem também não comprova falha de notificação.",
      "Nenhuma ausência foi convertida em zero.",
      "Cobertura do Espírito Santo exige avaliação específica.",
      "Compatibilização parcial do DF preservada.",
      "Populações somadas apenas quando válidas.",
      "Base principal e painel fixo não foram alterados."
    )
  )
  
  saida <- file.path(
    pasta,
    "br_57_auditoria_ausencias_municipais.rds"
  )
  
  saveRDS(resultado, saida, version = 2, compress = FALSE)
  stopifnot(identical(resultado, readRDS(saida)))
  
  cat("\nRASTREAMENTO DAS CONTAGENS\n")
  print(resumo, n = Inf, width = Inf)
  
  cat("\nSITUAÇÕES QUE EXIGEM REVISÃO DA INTEGRAÇÃO\n")
  print(problemas_integracao, n = 30, width = Inf)
  
  cat("\nAUSÊNCIAS POR QUINTIL DE RENDA\n")
  print(selecao_quintil, n = Inf, width = Inf)
  
  cat("\nEXEMPLOS DE MUNICÍPIOS SEM CONTAGEM\n")
  print(
    ausencias |>
      arrange(ano, regiao, codigo_ibge) |>
      slice_head(n = 20),
    width = Inf
  )
  
  message(
    "\nEtapa 57 concluída.",
    "\nAuditoria salva e relida com sucesso.",
    "\nNenhum zero imputado e nenhuma base principal alterada."
  )
  
  invisible(resultado)
}

auditoria57 <- executar_etapa57()