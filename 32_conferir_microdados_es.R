# ============================================================
# 32 — Importar e conferir os microdados de dengue do ES
# Não integrar ao SINAN nem calcular incidência nesta etapa.
# ============================================================

library(tidyverse)

# 1. Preparar caminhos ----------------------------------------

pasta_entrada <- "dados_brutos/dengue_es"
pasta_saida <- "resultados/tabelas"
pasta_tratada <- "dados_tratados/dengue_es"

dir.create(pasta_saida, recursive = TRUE, showWarnings = FALSE)
dir.create(pasta_tratada, recursive = TRUE, showWarnings = FALSE)

arquivos <- c(
  "dengue_2020_2022.csv",
  "DENGUE_2023.csv",
  "DENGUE_2024.csv"
)

caminhos <- file.path(pasta_entrada, arquivos)

if (!all(file.exists(caminhos))) {
  stop(
    "Arquivos não encontrados:\n",
    paste(caminhos[!file.exists(caminhos)], collapse = "\n")
  )
}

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

formatar_numero <- function(x) {
  format(
    x,
    big.mark = ".",
    decimal.mark = ",",
    scientific = FALSE,
    trim = TRUE
  )
}

# 2. Função para conferir datas distintas ---------------------
# Converter apenas valores distintos reduz o processamento.
# DATA_DIAGNOSTICO mantém o significado original, ainda pendente
# de confirmação documental.

conferir_datas <- function(valores, campo, arquivo) {
  
  tabela <- tibble(valor_original = valores) |>
    count(valor_original, name = "registros")
  
  formato_iso <- !is.na(tabela$valor_original) &
    str_detect(
      tabela$valor_original,
      "^[0-9]{4}-[0-9]{2}-[0-9]{2}$"
    )
  
  datas <- as.Date(rep(NA_character_, nrow(tabela)))
  
  datas[formato_iso] <- suppressWarnings(
    as.Date(
      tabela$valor_original[formato_iso],
      format = "%Y-%m-%d"
    )
  )
  
  # Conferir se a conversão preservou exatamente a data original.
  valida <- formato_iso &
    !is.na(datas) &
    format(datas, "%Y-%m-%d") == tabela$valor_original
  
  valida[is.na(valida)] <- FALSE
  datas[!valida] <- as.Date(NA_character_)
  
  tabela |>
    mutate(
      arquivo = arquivo,
      campo = campo,
      data_convertida = datas,
      ano_calendario = as.integer(format(datas, "%Y")),
      situacao = case_when(
        is.na(valor_original) ~ "Ausente",
        !valida ~ "Formato ou data inválida",
        TRUE ~ "Data válida no calendário"
      )
    ) |>
    select(
      arquivo, campo, valor_original, data_convertida,
      ano_calendario, situacao, registros
    )
}

# 3. Ler um arquivo por vez -----------------------------------

resumos <- list()
classificacoes <- list()
residencias <- list()
datas_detalhadas <- list()
identificadores <- list()

for (i in seq_along(caminhos)) {
  
  nome_arquivo <- arquivos[[i]]
  
  message(
    i, "/", length(caminhos),
    " — Lendo ", nome_arquivo, "..."
  )
  
  cabecalho <- read_csv(
    caminhos[[i]],
    n_max = 0,
    locale = locale(encoding = "Windows-1252"),
    show_col_types = FALSE,
    name_repair = "minimal"
  )
  
  if (anyDuplicated(names(cabecalho)) > 0L) {
    stop("Cabeçalho duplicado em: ", nome_arquivo)
  }
  
  faltantes <- setdiff(campos, names(cabecalho))
  
  if (length(faltantes) > 0L) {
    stop(
      "Campos ausentes em ", nome_arquivo, ": ",
      paste(faltantes, collapse = ", ")
    )
  }
  
  dados <- read_csv(
    caminhos[[i]],
    col_select = all_of(campos),
    col_types = cols(.default = col_character()),
    locale = locale(encoding = "Windows-1252"),
    na = c("", "NA"),
    trim_ws = TRUE,
    show_col_types = FALSE,
    progress = FALSE
  )
  
  problemas <- problems(dados)
  
  if (nrow(problemas) > 0L) {
    stop(
      "Problemas de leitura em ", nome_arquivo,
      ". A importação precisa ser revisada."
    )
  }
  
  stopifnot(nrow(dados) > 0L)
  
  dados <- dados |>
    mutate(
      across(
        everything(),
        ~ na_if(str_trim(.x), "")
      ),
      arquivo_origem = nome_arquivo,
      codigo_residencia_original = IBGE_CODE_PACIENTE,
      uf_residencia_declarada = str_to_upper(UF_PACIENTE),
      formato_codigo = case_when(
        is.na(IBGE_CODE_PACIENTE) ~ "Ausente",
        str_detect(IBGE_CODE_PACIENTE, "^[0-9]{6}$") ~
          "6 dígitos",
        str_detect(IBGE_CODE_PACIENTE, "^[0-9]{7}$") ~
          "7 dígitos",
        TRUE ~ "Outro formato"
      ),
      prefixo_residencia = if_else(
        formato_codigo %in% c("6 dígitos", "7 dígitos"),
        str_sub(IBGE_CODE_PACIENTE, 1, 2),
        NA_character_
      )
    )
  
  # Número de notificação repetido é uma pendência de avaliação.
  # Não significa automaticamente que o registro é duplicado.
  
  contagem_ids <- dados |>
    filter(!is.na(NUM_NOTIFICACAO)) |>
    count(NUM_NOTIFICACAO, name = "ocorrencias")
  
  resumos[[i]] <- tibble(
    arquivo = nome_arquivo,
    registros = nrow(dados),
    notificacao_sem_numero = sum(is.na(dados$NUM_NOTIFICACAO)),
    numeros_repetidos_no_arquivo =
      sum(contagem_ids$ocorrencias > 1L),
    linhas_com_numero_repetido =
      sum(contagem_ids$ocorrencias[
        contagem_ids$ocorrencias > 1L
      ]),
    uf_declarada_es =
      sum(dados$uf_residencia_declarada == "ES", na.rm = TRUE),
    codigo_com_prefixo_32 =
      sum(dados$prefixo_residencia == "32", na.rm = TRUE),
    residencia_sem_codigo =
      sum(is.na(dados$codigo_residencia_original))
  )
  
  classificacoes[[i]] <- dados |>
    count(
      arquivo_origem,
      C_CLASSIFIC,
      name = "registros"
    )
  
  residencias[[i]] <- dados |>
    count(
      arquivo_origem,
      uf_residencia_declarada,
      formato_codigo,
      prefixo_residencia,
      name = "registros"
    )
  
  datas_arquivo <- bind_rows(
    conferir_datas(
      dados$DATA_NOTIFICACAO,
      "DATA_NOTIFICACAO",
      nome_arquivo
    ),
    conferir_datas(
      dados$DATA_DIAGNOSTICO,
      "DATA_DIAGNOSTICO",
      nome_arquivo
    )
  )
  
  totais_datas <- datas_arquivo |>
    group_by(campo) |>
    summarise(total = sum(registros), .groups = "drop")
  
  stopifnot(all(totais_datas$total == nrow(dados)))
  
  datas_detalhadas[[i]] <- datas_arquivo
  
  # Identificadores usados somente na conferência local.
  # Não serão exibidos nos relatórios.
  identificadores[[i]] <- contagem_ids |>
    mutate(arquivo_origem = nome_arquivo)
  
  # Salvar os campos selecionados sem o número da notificação.
  destino <- file.path(
    pasta_tratada,
    paste0(
      tools::file_path_sans_ext(nome_arquivo),
      "_campos_conferencia.rds"
    )
  )
  
  saveRDS(
    dados |> select(-NUM_NOTIFICACAO),
    destino
  )
  
  message(
    "   Concluído: ",
    formatar_numero(nrow(dados)),
    " registros."
  )
  
  rm(dados, contagem_ids, datas_arquivo)
}

# 4. Reunir os relatórios -------------------------------------

resumo <- bind_rows(resumos)
classificacao <- bind_rows(classificacoes)
residencia <- bind_rows(residencias)
datas <- bind_rows(datas_detalhadas)

resumo_datas <- datas |>
  group_by(
    arquivo, campo, situacao, ano_calendario
  ) |>
  summarise(
    registros = sum(registros),
    .groups = "drop"
  )

ids_por_arquivo <- bind_rows(identificadores)

ids_entre_arquivos <- ids_por_arquivo |>
  group_by(NUM_NOTIFICACAO) |>
  summarise(
    quantidade_arquivos = n_distinct(arquivo_origem),
    registros = sum(ocorrencias),
    .groups = "drop"
  )

resumo_repeticoes <- tibble(
  numeros_presentes_em_mais_de_um_arquivo =
    sum(ids_entre_arquivos$quantidade_arquivos > 1L),
  linhas_associadas_a_esses_numeros =
    sum(ids_entre_arquivos$registros[
      ids_entre_arquivos$quantidade_arquivos > 1L
    ])
)

# Remover identificadores da memória após a conferência.
rm(
  identificadores,
  ids_por_arquivo,
  ids_entre_arquivos
)

# 5. Salvar resultados e documentação -------------------------

relatorios <- list(
  es_microdados_resumo = resumo,
  es_microdados_classificacao = classificacao,
  es_microdados_residencia = residencia,
  es_microdados_datas_detalhadas = datas,
  es_microdados_resumo_datas = resumo_datas,
  es_microdados_repeticoes_entre_arquivos = resumo_repeticoes
)

iwalk(relatorios, function(tabela, nome) {
  write_excel_csv2(
    tabela,
    file.path(pasta_saida, paste0(nome, ".csv"))
  )
})

writeLines(
  c(
    "MICRODADOS DE DENGUE — ESPÍRITO SANTO",
    paste("Data de processamento:", Sys.Date()),
    paste0(
      "Página de origem informada: ",
      "https://app.wiki.saude.es.gov.br/pt-br/",
      "vigilanciasaude/sistema-de-informacao-e-dados/microdados"
    ),
    paste("Arquivos:", paste(arquivos, collapse = "; ")),
    "Leitura: CSV separado por vírgula; Windows-1252.",
    "Datas resumidas por ano civil, apenas para conferência.",
    paste0(
      "DATA_DIAGNOSTICO: significado epidemiológico ",
      "ainda precisa de confirmação documental."
    ),
    "Classificações preservadas sem recodificação.",
    "Códigos de residência preservados sem completar dígitos.",
    paste0(
      "Repetição do número de notificação não comprova ",
      "duplicidade de pessoas ou episódios."
    ),
    "Nenhum registro excluído ou integrado ao SINAN.",
    "Nenhuma incidência calculada.",
    paste0(
      "Na consulta à página em 27/10/2026, dengue de 2025 ",
      "constava como aguardando fechamento de base de dados."
    )
  ),
  file.path(pasta_tratada, "fonte_e_notas_conferencia.txt")
)

# 6. Mostrar as conferências ----------------------------------

cat("\nRESUMO DOS ARQUIVOS\n")
print(resumo, n = Inf, width = Inf)

cat("\nCLASSIFICAÇÕES ORIGINAIS\n")
print(classificacao, n = Inf, width = Inf)

cat("\nDATAS — ANOS CIVIS, SEM FILTRAR REGISTROS\n")
print(resumo_datas, n = Inf, width = Inf)

cat("\nNÚMEROS DE NOTIFICAÇÃO PRESENTES EM MAIS DE UM ARQUIVO\n")
print(resumo_repeticoes, width = Inf)

message(
  "\nEtapa 32 concluída.",
  "\nCampos selecionados e relatórios salvos.",
  "\nBase principal preservada."
)