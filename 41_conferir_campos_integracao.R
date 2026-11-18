# ============================================================
# 41 — Verificar campos disponíveis para integração nacional
# Lê somente cabeçalhos. Nenhum registro individual é exibido.
# ============================================================

library(readr)
library(dplyr)
library(tibble)

executar_etapa41 <- function() {
  
  pasta_saida <- "resultados/tabelas"
  
  dir.create(
    pasta_saida,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  # 1. Localizar os arquivos nacionais ------------------------
  
  arquivos_nacionais <- vapply(
    2022:2025,
    function(ano) {
      
      pasta <- file.path("dados_brutos/dengue", ano)
      
      encontrados <- list.files(
        pasta,
        pattern = "\\.csv$",
        full.names = TRUE,
        recursive = TRUE,
        ignore.case = TRUE
      )
      
      if (length(encontrados) != 1L) {
        stop("Esperado um único CSV em: ", pasta)
      }
      
      encontrados[[1]]
    },
    character(1)
  )
  
  arquivos_es <- file.path(
    "dados_brutos/dengue_es",
    c(
      "dengue_2020_2022.csv",
      "DENGUE_2023.csv",
      "DENGUE_2024.csv"
    )
  )
  
  arquivos <- tibble(
    fonte = c(rep("SINAN nacional", 4), rep("e-SUS VS estadual", 3)),
    caminho = c(arquivos_nacionais, arquivos_es)
  )
  
  if (any(!file.exists(arquivos$caminho))) {
    stop(
      "Arquivos não encontrados:\n",
      paste(
        arquivos$caminho[!file.exists(arquivos$caminho)],
        collapse = "\n"
      )
    )
  }
  
  # 2. Definir campos candidatos, sem presumir equivalência ----
  
  candidatos <- tribble(
    ~componente,                 ~campo_sinan,  ~campo_es,
    "Número de notificação",     "NU_NOTIFIC",  "NUM_NOTIFICACAO",
    "Data de notificação",       "DT_NOTIFIC",  "DATA_NOTIFICACAO",
    "Município de notificação",  "ID_MUNICIP",  "CODIGO_IBGE_UNIDADE",
    "Unidade notificadora",      "ID_UNIDADE",  "CNES",
    "Município de residência",   "ID_MN_RESI",  "IBGE_CODE_PACIENTE",
    "Sexo",                     "CS_SEXO",     "SEXO",
    "Classificação final",       "CLASSI_FIN",  "C_CLASSIFIC",
    "Critério de classificação","CRITERIO",    "C_CRIT_CONF_DESC",
    "Evolução",                 "EVOLUCAO",    "C_EVOLUC_CASO",
    "Sistema de origem",        "TP_SISTEMA",  NA_character_
  )
  
  presencas <- vector("list", nrow(arquivos))
  cabecalhos <- vector("list", nrow(arquivos))
  
  # 3. Ler somente os nomes das colunas -----------------------
  
  for (i in seq_len(nrow(arquivos))) {
    
    caminho <- arquivos$caminho[[i]]
    fonte_atual <- arquivos$fonte[[i]]
    
    message(
      i, "/", nrow(arquivos),
      " — Conferindo ", basename(caminho), "..."
    )
    
    if (fonte_atual == "e-SUS VS estadual") {
      
      separador <- ","
      codificacao <- "Windows-1252"
      
    } else {
      
      codificacao <- "Latin1"
      
      linha <- read_lines(
        caminho,
        n_max = 1,
        locale = locale(encoding = codificacao),
        progress = FALSE
      )
      
      if (length(linha) != 1L) {
        stop("Cabeçalho ausente: ", caminho)
      }
      
      opcoes <- c(";", ",", "\t")
      
      frequencias <- vapply(
        opcoes,
        function(sep) {
          nchar(linha) -
            nchar(gsub(sep, "", linha, fixed = TRUE))
        },
        integer(1)
      )
      
      if (
        max(frequencias) == 0L ||
        sum(frequencias == max(frequencias)) != 1L
      ) {
        stop("Separador não identificado: ", caminho)
      }
      
      separador <- opcoes[[which.max(frequencias)]]
    }
    
    cabecalho <- read_delim(
      caminho,
      delim = separador,
      n_max = 0,
      col_types = cols(.default = col_character()),
      locale = locale(encoding = codificacao),
      name_repair = "minimal",
      show_col_types = FALSE,
      progress = FALSE
    )
    
    nomes <- toupper(trimws(names(cabecalho)))
    
    if (
      length(nomes) == 0L ||
      any(nomes == "") ||
      anyDuplicated(nomes)
    ) {
      stop("Cabeçalho vazio ou com nomes duplicados: ", caminho)
    }
    
    cabecalhos[[i]] <- tibble(
      fonte = fonte_atual,
      arquivo = basename(caminho),
      campo_original = names(cabecalho),
      campo_padronizado = nomes
    )
    
    campos_esperados <- if (fonte_atual == "SINAN nacional") {
      candidatos$campo_sinan
    } else {
      candidatos$campo_es
    }
    
    presencas[[i]] <- tibble(
      fonte = fonte_atual,
      arquivo = basename(caminho),
      componente = candidatos$componente,
      campo_candidato = campos_esperados,
      presente = ifelse(
        is.na(campos_esperados),
        NA,
        campos_esperados %in% nomes
      )
    )
  }
  
  presenca <- bind_rows(presencas)
  campos <- bind_rows(cabecalhos)
  
  resumo <- presenca |>
    group_by(fonte, componente, campo_candidato) |>
    summarise(
      arquivos_avaliados = n(),
      arquivos_com_campo = sum(presente %in% TRUE),
      .groups = "drop"
    ) |>
    mutate(
      situacao = case_when(
        is.na(campo_candidato) ~ "Sem candidato definido",
        arquivos_com_campo == arquivos_avaliados ~
          "Presente em todos",
        arquivos_com_campo == 0L ~ "Ausente em todos",
        TRUE ~ "Presença parcial"
      )
    )
  
  # 4. Salvar somente metadados -------------------------------
  
  write_excel_csv2(
    presenca,
    file.path(pasta_saida, "br_41_presenca_campos_por_arquivo.csv")
  )
  
  write_excel_csv2(
    campos,
    file.path(pasta_saida, "br_41_cabecalhos_fontes.csv")
  )
  
  write_excel_csv2(
    resumo,
    file.path(pasta_saida, "br_41_resumo_campos_integracao.csv")
  )
  
  cat("\nCAMPOS CANDIDATOS À COMPARAÇÃO ENTRE FONTES\n\n")
  
  print(
    as_tibble(resumo),
    n = Inf,
    width = Inf
  )
  
  message(
    "\nEtapa 41 concluída.",
    "\nSomente cabeçalhos foram lidos.",
    "\nPresença de campos não comprova equivalência dos identificadores.",
    "\nNenhum caso foi somado, excluído ou substituído."
  )
}

executar_etapa41()