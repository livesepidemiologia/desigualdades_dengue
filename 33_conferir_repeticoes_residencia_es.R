# ============================================================
# 33 — Conferir repetições e residência nos microdados do ES
# Nenhum registro será excluído ou integrado à base principal.
# ============================================================

library(tidyverse)

# 1. Arquivos e pastas ----------------------------------------

arquivos <- file.path(
  "dados_brutos/dengue_es",
  c(
    "dengue_2020_2022.csv",
    "DENGUE_2023.csv",
    "DENGUE_2024.csv"
  )
)

arquivo_populacao <- paste0(
  "dados_tratados/",
  "populacao_ms_2022_2025.rds"
)

pasta_saida <- "resultados/tabelas"

dir.create(
  pasta_saida,
  recursive = TRUE,
  showWarnings = FALSE
)

necessarios <- c(arquivos, arquivo_populacao)

if (!all(file.exists(necessarios))) {
  stop(
    "Arquivos não encontrados:\n",
    paste(
      necessarios[!file.exists(necessarios)],
      collapse = "\n"
    )
  )
}

# 2. Preparar correspondência municipal -----------------------
# Aqui conferimos a existência do código na série populacional.
# Isso não certifica população disponível em cada ano.

message("1/4 — Preparando a correspondência municipal...")

populacao <- readRDS(arquivo_populacao)

stopifnot("codigo_ibge" %in% names(populacao))

chaves <- populacao |>
  transmute(
    codigo_ibge = as.character(codigo_ibge)
  ) |>
  distinct() |>
  mutate(
    codigo_datasus = str_sub(codigo_ibge, 1, 6),
    codigo_uf = str_sub(codigo_ibge, 1, 2)
  )

stopifnot(
  !anyNA(chaves$codigo_ibge),
  all(str_detect(chaves$codigo_ibge, "^[0-9]{7}$")),
  !anyDuplicated(chaves$codigo_ibge),
  !anyDuplicated(chaves$codigo_datasus)
)

ufs <- tibble(
  codigo_uf = c(
    "11", "12", "13", "14", "15", "16", "17",
    "21", "22", "23", "24", "25", "26", "27", "28", "29",
    "31", "32", "33", "35",
    "41", "42", "43",
    "50", "51", "52", "53"
  ),
  uf_codigo = c(
    "RO", "AC", "AM", "RR", "PA", "AP", "TO",
    "MA", "PI", "CE", "RN", "PB", "PE", "AL", "SE", "BA",
    "MG", "ES", "RJ", "SP",
    "PR", "SC", "RS",
    "MS", "MT", "GO", "DF"
  )
)

chaves <- chaves |>
  left_join(
    ufs,
    by = "codigo_uf",
    relationship = "many-to-one"
  )

stopifnot(!anyNA(chaves$uf_codigo))

# Aceitar códigos de 6 ou 7 dígitos por correspondência exata.
# Um código de 7 dígitos incorreto não será "corrigido"
# simplesmente retirando seu último dígito.

mapa_codigos <- bind_rows(
  chaves |>
    transmute(
      codigo_original = codigo_ibge,
      codigo_ibge,
      uf_codigo
    ),
  chaves |>
    transmute(
      codigo_original = codigo_datasus,
      codigo_ibge,
      uf_codigo
    )
)

stopifnot(!anyDuplicated(mapa_codigos$codigo_original))

# 3. Conferir cada arquivo ------------------------------------

campos <- c(
  "NUM_NOTIFICACAO",
  "DATA_NOTIFICACAO",
  "DATA_DIAGNOSTICO",
  "UF_PACIENTE",
  "IBGE_CODE_PACIENTE",
  "MUNICIPIO_PACIENTE",
  "C_CLASSIFIC",
  "C_CRIT_CONF_DESC",
  "C_EVOLUC_CASO"
)

campos_comparacao <- setdiff(campos, "NUM_NOTIFICACAO")

lista_repeticoes <- list()
lista_residencia <- list()
lista_pendencias <- list()
lista_resumos <- list()

for (i in seq_along(arquivos)) {
  
  nome <- basename(arquivos[[i]])
  
  message(
    "2/4 — Conferindo arquivo ",
    i, "/", length(arquivos), ": ", nome
  )
  
  dados <- read_csv(
    arquivos[[i]],
    col_select = all_of(campos),
    col_types = cols(.default = col_character()),
    locale = locale(encoding = "Windows-1252"),
    na = c("", "NA"),
    trim_ws = TRUE,
    show_col_types = FALSE,
    progress = FALSE
  )
  
  if (nrow(problems(dados)) > 0L) {
    stop("Problemas de leitura em: ", nome)
  }
  
  dados <- dados |>
    mutate(
      across(
        everything(),
        ~ na_if(str_trim(.x), "")
      )
    )
  
  # 3A. Identificar números repetidos -------------------------
  
  repetidos <- dados |>
    filter(!is.na(NUM_NOTIFICACAO)) |>
    count(NUM_NOTIFICACAO, name = "ocorrencias") |>
    filter(ocorrencias > 1L)
  
  # Relatório usa grupos locais, sem exibir o identificador.
  relatorio_repeticoes <- tibble(
    arquivo = character(),
    grupo = integer(),
    linhas = integer(),
    combinacoes_campos_selecionados = integer(),
    campos_com_diferenca = character(),
    resultado = character()
  )
  
  if (nrow(repetidos) > 0L) {
    
    relatorio_repeticoes <- map_dfr(
      seq_len(nrow(repetidos)),
      function(j) {
        
        numero <- repetidos$NUM_NOTIFICACAO[[j]]
        
        grupo <- dados |>
          filter(NUM_NOTIFICACAO == numero) |>
          select(all_of(campos_comparacao))
        
        diferentes <- campos_comparacao[
          vapply(
            grupo,
            function(x) n_distinct(x, na.rm = FALSE) > 1L,
            logical(1)
          )
        ]
        
        n_combinacoes <- nrow(distinct(grupo))
        
        tibble(
          arquivo = nome,
          grupo = j,
          linhas = nrow(grupo),
          combinacoes_campos_selecionados = n_combinacoes,
          campos_com_diferenca = if (
            length(diferentes) == 0L
          ) {
            "Nenhum nos campos selecionados"
          } else {
            paste(diferentes, collapse = "; ")
          },
          resultado = if (
            n_combinacoes == 1L
          ) {
            "Coincidem nos campos selecionados"
          } else {
            "Existem diferenças nos campos selecionados"
          }
        )
      }
    )
  }
  
  lista_repeticoes[[i]] <- relatorio_repeticoes
  
  # 3B. Validar residência ------------------------------------
  
  residencia <- dados |>
    transmute(
      codigo_original = IBGE_CODE_PACIENTE,
      municipio_informado = MUNICIPIO_PACIENTE,
      uf_declarada = str_to_upper(UF_PACIENTE)
    ) |>
    count(
      codigo_original,
      municipio_informado,
      uf_declarada,
      name = "registros"
    ) |>
    left_join(
      mapa_codigos,
      by = "codigo_original",
      relationship = "many-to-one",
      na_matches = "never"
    ) |>
    mutate(
      arquivo = nome,
      situacao_codigo = case_when(
        is.na(codigo_original) ~ "Código ausente",
        !str_detect(
          codigo_original,
          "^[0-9]{6,7}$"
        ) ~ "Formato inesperado",
        is.na(codigo_ibge) ~ "Código sem correspondência",
        TRUE ~ "Código encontrado"
      ),
      concordancia_uf = case_when(
        is.na(codigo_ibge) ~ "Não avaliável: código não validado",
        is.na(uf_declarada) ~ "UF declarada ausente",
        !uf_declarada %in% ufs$uf_codigo ~
          "UF declarada não reconhecida",
        uf_declarada == uf_codigo ~ "Concordante",
        TRUE ~ "Discordante"
      ),
      residencia_es = case_when(
        is.na(codigo_ibge) ~ "Código não validado",
        uf_codigo == "ES" ~ "Código municipal do ES",
        TRUE ~ "Código municipal de outra UF"
      )
    )
  
  stopifnot(sum(residencia$registros) == nrow(dados))
  
  lista_residencia[[i]] <- residencia
  
  lista_pendencias[[i]] <- residencia |>
    filter(
      situacao_codigo != "Código encontrado" |
        concordancia_uf != "Concordante"
    )
  
  lista_resumos[[i]] <- residencia |>
    group_by(
      arquivo,
      situacao_codigo,
      concordancia_uf,
      residencia_es
    ) |>
    summarise(
      registros = sum(registros),
      .groups = "drop"
    )
  
  rm(dados, repetidos)
}

# 4. Salvar relatórios ----------------------------------------

message("3/4 — Reunindo e salvando os relatórios...")

repeticoes <- bind_rows(lista_repeticoes)
residencia_detalhada <- bind_rows(lista_residencia)
pendencias <- bind_rows(lista_pendencias)
resumo_residencia <- bind_rows(lista_resumos)

relatorios <- list(
  es_repeticoes_campos_selecionados = repeticoes,
  es_residencia_validacao_codigos = residencia_detalhada,
  es_residencia_pendencias = pendencias,
  es_residencia_resumo_validacao = resumo_residencia
)

iwalk(relatorios, function(tabela, nome) {
  write_excel_csv2(
    tabela,
    file.path(pasta_saida, paste0(nome, ".csv"))
  )
})

writeLines(
  c(
    "ETAPA 33 — REPETIÇÕES E RESIDÊNCIA",
    paste("Data de processamento:", Sys.Date()),
    "Nenhum registro foi excluído.",
    "Nenhum número de notificação foi exportado.",
    paste0(
      "Coincidência nos campos selecionados não comprova ",
      "igualdade em todas as colunas do arquivo."
    ),
    paste0(
      "Códigos municipais conferidos por correspondência ",
      "exata de 6 ou 7 dígitos."
    ),
    paste0(
      "Existência do código na série populacional não ",
      "certifica denominador disponível em cada ano."
    ),
    "UF declarada e UF do código foram comparadas.",
    "Não foi adotada correção automática de residência.",
    "A sobreposição com o SINAN continua pendente.",
    "Base principal preservada."
  ),
  file.path(pasta_saida, "es_etapa33_notas.txt")
)

message("4/4 — Exibindo os resultados...")

cat("\nCONFERÊNCIA DOS NÚMEROS REPETIDOS\n")
print(repeticoes, n = Inf, width = Inf)

cat("\nRESUMO DA VALIDAÇÃO DE RESIDÊNCIA\n")
print(resumo_residencia, n = Inf, width = Inf)

cat("\nPENDÊNCIAS DE RESIDÊNCIA — PRIMEIRAS 30 COMBINAÇÕES\n")
print(
  pendencias |>
    select(
      arquivo,
      codigo_original,
      municipio_informado,
      uf_declarada,
      uf_codigo,
      registros,
      situacao_codigo,
      concordancia_uf
    ) |>
    arrange(desc(registros)),
  n = 30,
  width = Inf
)

message(
  "\nEtapa 33 concluída.",
  "\nRelatórios salvos; nenhum registro excluído."
)