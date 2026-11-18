# ============================================================
# 22 — Preparar contagens de dengue, 2022–2025
#
# Unidade temporal: ano epidemiológico dos primeiros sintomas.
# Unidade territorial: código de residência original.
#
# Esta etapa:
# - processa um arquivo por vez;
# - preserva os arquivos originais;
# - mantém pendências identificadas;
# - não corrige códigos municipais automaticamente;
# - ainda não calcula incidência.
# ============================================================

library(tidyverse)

# 1. Conferir a pasta do projeto e os arquivos ------------------

pasta_projeto <- path.expand("~/desigualdades_dengue")

if (!dir.exists(pasta_projeto)) {
  stop("Pasta do projeto não encontrada: ", pasta_projeto)
}

setwd(pasta_projeto)

dir.create(
  "dados_tratados",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "resultados/tabelas",
  recursive = TRUE,
  showWarnings = FALSE
)

anos <- 2022:2025

arquivos <- file.path(
  "dados_tratados",
  paste0("dengue_", anos, "_campos_selecionados.rds")
)

if (any(!file.exists(arquivos))) {
  stop(
    "Arquivos não encontrados:\n",
    paste(arquivos[!file.exists(arquivos)], collapse = "\n")
  )
}

campos <- c(
  "ID_AGRAVO",
  "DT_SIN_PRI",
  "ID_MN_RESI",
  "CLASSI_FIN"
)

# 2. Funções auxiliares ----------------------------------------

limpar_texto <- function(x) {
  x <- trimws(as.character(x))
  x[x == ""] <- NA_character_
  x
}

# Converter somente datas distintas para evitar lentidão.
mapear_datas <- function(valores) {
  
  texto <- unique(valores)
  
  formato_valido <- !is.na(texto) &
    grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", texto)
  
  datas <- as.Date(rep(NA_character_, length(texto)))
  
  datas[formato_valido] <- suppressWarnings(
    as.Date(texto[formato_valido], format = "%Y-%m-%d")
  )
  
  # Conferir se a conversão preservou exatamente a data.
  conversao_valida <- rep(FALSE, length(texto))
  
  indices <- which(formato_valido & !is.na(datas))
  
  conversao_valida[indices] <-
    format(datas[indices], "%Y-%m-%d") == texto[indices]
  
  datas[!conversao_valida] <- as.Date(NA_character_)
  
  tibble(
    data_sintomas_original = texto,
    data_sintomas = datas,
    ano_epidemiologico = as.integer(
      lubridate::epiyear(datas)
    ),
    situacao_data = case_when(
      is.na(texto) ~ "Data ausente",
      !conversao_valida ~ "Data inválida",
      TRUE ~ "Data válida"
    )
  )
}

contagens <- vector("list", length(anos))
resumos <- vector("list", length(anos))

# 3. Processar cada arquivo ------------------------------------

for (i in seq_along(anos)) {
  
  ano_atual <- anos[[i]]
  
  message(
    i, "/4 — Processando dengue de ", ano_atual, "..."
  )
  
  dados <- readRDS(arquivos[[i]])
  
  if (!all(campos %in% names(dados))) {
    stop("Campos necessários ausentes no arquivo de ", ano_atual)
  }
  
  total_original <- nrow(dados)
  
  if (total_original == 0L) {
    stop("Arquivo vazio: ", ano_atual)
  }
  
  # Agrupar preservando a quantidade de registros.
  # Isso NÃO é uma deduplicação.
  agrupados <- dados |>
    transmute(
      codigo_datasus = limpar_texto(ID_MN_RESI),
      agravo = toupper(limpar_texto(ID_AGRAVO)),
      classificacao_final = limpar_texto(CLASSI_FIN),
      data_sintomas_original = limpar_texto(DT_SIN_PRI)
    ) |>
    count(
      codigo_datasus,
      agravo,
      classificacao_final,
      data_sintomas_original,
      name = "registros"
    )
  
  rm(dados)
  invisible(gc())
  
  mapa_datas <- mapear_datas(
    agrupados$data_sintomas_original
  )
  
  agrupados <- agrupados |>
    left_join(
      mapa_datas,
      by = "data_sintomas_original",
      relationship = "many-to-one"
    ) |>
    mutate(
      ano_arquivo = ano_atual,
      
      situacao_temporal = case_when(
        situacao_data != "Data válida" ~ situacao_data,
        ano_epidemiologico != ano_arquivo ~
          "Ano epidemiológico diferente do arquivo",
        TRUE ~ "Ano epidemiológico correspondente"
      ),
      
      situacao_agravo = case_when(
        is.na(agravo) ~ "Agravo ausente",
        agravo == "A90" ~ "Dengue A90",
        TRUE ~ "Outro agravo: conferir"
      ),
      
      classificacao_descricao = case_when(
        is.na(classificacao_final) ~
          "Classificação ausente",
        classificacao_final == "0" ~
          "Código 0: significado não estabelecido",
        classificacao_final == "5" ~
          "Descartado",
        classificacao_final == "8" ~
          "Código 8: mantido separado para conferência",
        classificacao_final == "10" ~
          "Dengue",
        classificacao_final == "11" ~
          "Dengue com sinais de alarme",
        classificacao_final == "12" ~
          "Dengue grave",
        classificacao_final == "13" ~
          "Chikungunya",
        TRUE ~ "Outra classificação: conferir"
      ),
      
      # No conjunto específico de dengue, manter agravo ausente
      # com sinalização, sem preencher o campo original.
      agravo_elegivel = is.na(agravo) | agravo == "A90",
      
      # Regra ampla: excluir descartado e chikungunya.
      # NA, 0 e 8 permanecem identificados nas contagens.
      registro_nao_descartado =
        agravo_elegivel &
        !(classificacao_final %in% c("5", "13")),
      
      classificacao_10_12 =
        agravo_elegivel &
        classificacao_final %in% c("10", "11", "12"),
      
      temporal_elegivel =
        situacao_temporal ==
        "Ano epidemiológico correspondente",
      
      residencia_formato_valido =
        !is.na(codigo_datasus) &
        str_detect(codigo_datasus, "^[0-9]{6}$")
    )
  
  stopifnot(sum(agrupados$registros) == total_original)
  
  # Impedir que códigos inesperados sejam incorporados
  # silenciosamente.
  inesperados <- agrupados |>
    filter(
      (!is.na(agravo) & agravo != "A90") |
        (
          !is.na(classificacao_final) &
            !(classificacao_final %in%
                c("0", "5", "8", "10", "11", "12", "13"))
        )
    )
  
  if (nrow(inesperados) > 0L) {
    
    write_excel_csv2(
      inesperados,
      file.path(
        "resultados/tabelas",
        paste0("dengue_", ano_atual, "_codigos_inesperados.csv")
      )
    )
    
    stop(
      "Há códigos inesperados em ", ano_atual,
      ". Confira o relatório antes de continuar."
    )
  }
  
  # Preservar todas as combinações e suas frequências.
  saveRDS(
    agrupados,
    file.path(
      "dados_tratados",
      paste0("dengue_", ano_atual, "_grupos_classificados.rds")
    )
  )
  
  # Relatório das pendências temporais.
  pendencias_temporais <- agrupados |>
    filter(!temporal_elegivel)
  
  write_excel_csv2(
    pendencias_temporais,
    file.path(
      "resultados/tabelas",
      paste0("dengue_", ano_atual, "_pendencias_temporais.csv")
    )
  )
  
  # Contar por código original de residência.
  # Códigos ausentes e não reconhecidos continuam na tabela.
  # Ter seis dígitos NÃO garante correspondência municipal.
  contagens[[i]] <- agrupados |>
    filter(temporal_elegivel) |>
    group_by(
      ano = ano_epidemiologico,
      codigo_datasus,
      residencia_formato_valido
    ) |>
    summarise(
      registros_no_periodo = sum(registros),
      
      casos_provaveis_operacional = sum(
        registros[registro_nao_descartado]
      ),
      
      registros_classificacao_10_12 = sum(
        registros[classificacao_10_12]
      ),
      
      provaveis_codigo_8 = sum(
        registros[
          registro_nao_descartado &
            classificacao_final %in% "8"
        ]
      ),
      
      provaveis_codigo_0 = sum(
        registros[
          registro_nao_descartado &
            classificacao_final %in% "0"
        ]
      ),
      
      provaveis_classificacao_ausente = sum(
        registros[
          registro_nao_descartado &
            is.na(classificacao_final)
        ]
      ),
      
      provaveis_agravo_ausente = sum(
        registros[
          registro_nao_descartado &
            is.na(agravo)
        ]
      ),
      
      .groups = "drop"
    )
  
  resumos[[i]] <- agrupados |>
    summarise(
      ano_arquivo = ano_atual,
      registros_originais = sum(registros),
      
      registros_temporalmente_elegiveis = sum(
        registros[temporal_elegivel]
      ),
      
      registros_com_pendencia_temporal = sum(
        registros[!temporal_elegivel]
      ),
      
      casos_provaveis_operacional = sum(
        registros[
          temporal_elegivel & registro_nao_descartado
        ]
      ),
      
      registros_classificacao_10_12 = sum(
        registros[
          temporal_elegivel & classificacao_10_12
        ]
      ),
      
      provaveis_sem_codigo_residencia = sum(
        registros[
          temporal_elegivel &
            registro_nao_descartado &
            is.na(codigo_datasus)
        ]
      )
    )
  
  rm(agrupados, mapa_datas, pendencias_temporais, inesperados)
  invisible(gc())
}

# 4. Reunir e conferir -----------------------------------------

contagem_residencia <- bind_rows(contagens)
resumo <- bind_rows(resumos)

stopifnot(
  !anyDuplicated(
    contagem_residencia[c("ano", "codigo_datasus")]
  ),
  
  all(
    resumo$registros_originais ==
      resumo$registros_temporalmente_elegiveis +
      resumo$registros_com_pendencia_temporal
  ),
  
  all(
    contagem_residencia$casos_provaveis_operacional ==
      contagem_residencia$registros_classificacao_10_12 +
      contagem_residencia$provaveis_codigo_8 +
      contagem_residencia$provaveis_codigo_0 +
      contagem_residencia$provaveis_classificacao_ausente
  )
)

conferencia <- contagem_residencia |>
  group_by(ano) |>
  summarise(
    soma_contagem = sum(casos_provaveis_operacional),
    .groups = "drop"
  ) |>
  left_join(
    resumo |>
      select(
        ano = ano_arquivo,
        casos_provaveis_operacional
      ),
    by = "ano",
    relationship = "one-to-one"
  )

stopifnot(
  all(
    conferencia$soma_contagem ==
      conferencia$casos_provaveis_operacional
  )
)

# 5. Salvar ----------------------------------------------------

saveRDS(
  contagem_residencia,
  "dados_tratados/dengue_2022_2025_contagem_residencia_original.rds"
)

write_excel_csv2(
  contagem_residencia,
  "dados_tratados/dengue_2022_2025_contagem_residencia_original.csv"
)

write_excel_csv2(
  resumo,
  "resultados/tabelas/dengue_2022_2025_resumo_contagem.csv"
)

writeLines(
  c(
    "ETAPA 22 — DEFINIÇÃO OPERACIONAL DAS CONTAGENS",
    "",
    "Período: ano epidemiológico dos primeiros sintomas.",
    "Data convertida somente entre valores distintos.",
    "Registros com ano epidemiológico diferente do arquivo",
    "ou data ausente/inválida permanecem em relatórios separados.",
    "",
    "Contagem ampla: registros do conjunto de dengue,",
    "com agravo A90 ou ausente, exceto CLASSI_FIN 5 e 13.",
    "CLASSI_FIN 0, 8 e ausente são preservados e quantificados.",
    "Não se atribui significado ao código 0.",
    "",
    "Contagem restrita: CLASSI_FIN 10, 11 ou 12.",
    "Esta contagem não equivale a confirmação laboratorial.",
    "",
    "Agravo ausente: mantido com sinalização pela proveniência",
    "do arquivo específico de dengue; não foi preenchido.",
    "",
    "Residência: código original, sem recodificação.",
    "Não foram criados zeros para municípios sem registros.",
    "Não foi realizada deduplicação.",
    "Nenhuma incidência foi calculada.",
    "Cobertura territorial e compatibilidade com denominadores",
    "ainda devem ser resolvidas antes da base analítica final.",
    "",
    "Fontes:",
    "https://dadosabertos.saude.gov.br/dataset/arboviroses-dengue",
    paste0(
      "https://portalsinan.saude.gov.br/images/documentos/",
      "Agravos/Dengue/DIC_DADOS_ONLINE.pdf"
    )
  ),
  "dados_tratados/dengue_2022_2025_regras_contagem.txt"
)

# 6. Mostrar resultados ---------------------------------------

cat("\nRESUMO DAS CONTAGENS\n")
print(resumo, n = Inf, width = Inf)

cat("\nEXEMPLOS DA CONTAGEM POR CÓDIGO DE RESIDÊNCIA\n")
print(head(contagem_residencia), width = Inf)

message(
  "Etapa 22 concluída. Contagens salvas; ",
  "compatibilização municipal ainda pendente."
)