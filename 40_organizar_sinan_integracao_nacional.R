# ============================================================
# 40 — Preparar SINAN para integração nacional
#
# Unidade: município de residência e ano civil da notificação.
# Preserva município de notificação e classificação original.
#
# Não soma SINAN e e-SUS VS.
# Não substitui a base nacional anterior.
# Não calcula incidência.
# ============================================================

library(dplyr)
library(readr)
library(stringr)
library(tibble)

executar_etapa40 <- function() {
  
  pasta_saida <- "dados_tratados/integracao_nacional"
  pasta_relatorios <- "resultados/tabelas"
  
  dir.create(
    pasta_saida,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  dir.create(
    pasta_relatorios,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  anos <- 2022:2025
  
  campos <- c(
    "ID_AGRAVO",
    "DT_NOTIFIC",
    "ID_MN_RESI",
    "ID_MUNICIP",
    "CLASSI_FIN"
  )
  
  limpar <- function(x) {
    x <- trimws(as.character(x))
    x[x %in% c("", "NA", "NULL")] <- NA_character_
    x
  }
  
  formatar_numero <- function(x) {
    format(
      x,
      big.mark = ".",
      decimal.mark = ",",
      scientific = FALSE,
      trim = TRUE
    )
  }
  
  # Prefixo de UF usado apenas para descrever os registros.
  # Não equivale à validação do código municipal completo.
  ufs_validas <- c(
    "11", "12", "13", "14", "15", "16", "17",
    "21", "22", "23", "24", "25", "26", "27",
    "28", "29", "31", "32", "33", "35",
    "41", "42", "43", "50", "51", "52", "53"
  )
  
  identificar_uf <- function(codigo) {
    
    prefixo <- substr(codigo, 1, 2)
    
    formato_valido <- !is.na(codigo) &
      grepl("^[0-9]{6,7}$", codigo)
    
    ifelse(
      formato_valido & prefixo %in% ufs_validas,
      prefixo,
      NA_character_
    )
  }
  
  # 1. Localizar os quatro CSV já extraídos --------------------
  
  arquivos <- vapply(
    anos,
    function(ano) {
      
      pasta <- file.path(
        "dados_brutos",
        "dengue",
        as.character(ano)
      )
      
      encontrados <- list.files(
        pasta,
        pattern = "\\.csv$",
        full.names = TRUE,
        recursive = TRUE,
        ignore.case = TRUE
      )
      
      if (length(encontrados) != 1L) {
        stop(
          "Era esperado um único CSV em: ", pasta,
          "\nEncontrados: ", length(encontrados),
          "\nConfira a pasta antes de continuar."
        )
      }
      
      encontrados[[1]]
    },
    character(1)
  )
  
  agregados <- vector("list", length(anos))
  conferencias <- vector("list", length(anos))
  
  # 2. Processar um arquivo por vez ---------------------------
  
  for (i in seq_along(anos)) {
    
    ano_arquivo <- anos[[i]]
    arquivo <- arquivos[[i]]
    
    message(
      i, "/4 — Processando SINAN ", ano_arquivo, "..."
    )
    
    # Identificar o separador somente pelo cabeçalho.
    # Os campos numéricos e as datas serão lidos como texto.
    primeira_linha <- read_lines(
      arquivo,
      n_max = 1,
      locale = locale(encoding = "Latin1"),
      progress = FALSE
    )
    
    if (length(primeira_linha) != 1L) {
      stop("Cabeçalho não encontrado: ", arquivo)
    }
    
    separadores <- c(";", ",", "\t")
    
    ocorrencias <- vapply(
      separadores,
      function(separador) {
        str_count(primeira_linha, fixed(separador))
      },
      integer(1)
    )
    
    if (
      max(ocorrencias) == 0L ||
      sum(ocorrencias == max(ocorrencias)) != 1L
    ) {
      stop("Não foi possível identificar o separador: ", arquivo)
    }
    
    separador <- separadores[[which.max(ocorrencias)]]
    
    cabecalho <- read_delim(
      arquivo,
      delim = separador,
      n_max = 0,
      col_types = cols(.default = col_character()),
      locale = locale(encoding = "Latin1"),
      name_repair = "minimal",
      show_col_types = FALSE,
      progress = FALSE
    )
    
    nomes_originais <- names(cabecalho)
    nomes_padronizados <- toupper(trimws(nomes_originais))
    
    if (anyDuplicated(nomes_padronizados)) {
      stop("Nomes de colunas duplicados: ", arquivo)
    }
    
    faltantes <- setdiff(campos, nomes_padronizados)
    
    if (length(faltantes) > 0L) {
      stop(
        "Campos ausentes em ", basename(arquivo), ": ",
        paste(faltantes, collapse = ", "),
        "\nNenhum campo substituto foi presumido."
      )
    }
    
    selecionadas <- nomes_originais[
      match(campos, nomes_padronizados)
    ]
    
    dados <- read_delim(
      arquivo,
      delim = separador,
      col_select = all_of(selecionadas),
      col_types = cols(.default = col_character()),
      locale = locale(encoding = "Latin1"),
      name_repair = "minimal",
      show_col_types = FALSE,
      progress = FALSE,
      lazy = FALSE,
      num_threads = 1
    )
    
    problemas <- problems(dados)
    
    write_excel_csv2(
      problemas,
      file.path(
        pasta_relatorios,
        paste0("br_40_problemas_leitura_", ano_arquivo, ".csv")
      )
    )
    
    if (nrow(problemas) > 0L) {
      stop(
        "Há problemas de leitura em ", ano_arquivo,
        ". Consulte o relatório."
      )
    }
    
    names(dados) <- toupper(trimws(names(dados)))
    dados <- dados |> mutate(across(everything(), limpar))
    
    total_lido <- nrow(dados)
    
    if (total_lido == 0L) {
      stop("Arquivo sem registros: ", arquivo)
    }
    
    # Conferir datas distintas antes de aplicá-las à base.
    mapa_datas <- tibble(
      DT_NOTIFIC = unique(dados$DT_NOTIFIC)
    )
    
    mapa_datas$data <- suppressWarnings(
      as.Date(mapa_datas$DT_NOTIFIC, format = "%Y-%m-%d")
    )
    
    mapa_datas$valida <- with(
      mapa_datas,
      !is.na(DT_NOTIFIC) &
        grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", DT_NOTIFIC) &
        !is.na(data) &
        format(data, "%Y-%m-%d") == DT_NOTIFIC
    )
    
    mapa_datas$valida[is.na(mapa_datas$valida)] <- FALSE
    
    pendencias_datas <- mapa_datas |>
      filter(!valida)
    
    write_excel_csv2(
      pendencias_datas,
      file.path(
        pasta_relatorios,
        paste0("br_40_pendencias_datas_", ano_arquivo, ".csv")
      )
    )
    
    if (nrow(pendencias_datas) > 0L) {
      stop(
        "Existem datas ausentes ou fora do formato esperado em ",
        ano_arquivo,
        ". Nenhuma data foi imputada."
      )
    }
    
    mapa_datas$ano <- as.integer(
      format(mapa_datas$data, "%Y")
    )
    
    dados$ano <- mapa_datas$ano[
      match(dados$DT_NOTIFIC, mapa_datas$DT_NOTIFIC)
    ]
    
    # Preservar todos os registros, inclusive anos inesperados.
    # Nenhum filtro de caso nesta agregação.
    agregado <- dados |>
      count(
        ano,
        ID_MN_RESI,
        ID_MUNICIP,
        ID_AGRAVO,
        CLASSI_FIN,
        name = "registros"
      ) |>
      mutate(ano_arquivo = ano_arquivo)
    
    stopifnot(sum(agregado$registros) == total_lido)
    
    agregados[[i]] <- agregado
    
    conferencias[[i]] <- tibble(
      ano_arquivo = ano_arquivo,
      arquivo = basename(arquivo),
      registros_lidos = total_lido,
      registros_agregados = sum(agregado$registros),
      registros_ano_diferente = sum(
        agregado$registros[agregado$ano != ano_arquivo]
      )
    )
    
    message(
      "   Conferidos: ", formatar_numero(total_lido),
      " registros."
    )
    
    rm(dados, agregado, cabecalho, mapa_datas)
    invisible(gc())
  }
  
  # 3. Reunir as contagens nacionais --------------------------
  
  contagens <- bind_rows(agregados) |>
    mutate(
      uf_residencia_prefixo = identificar_uf(ID_MN_RESI),
      uf_notificacao_prefixo = identificar_uf(ID_MUNICIP),
      
      # Reproduz a definição operacional anterior.
      # Não certifica a classificação epidemiológica dos registros.
      agravo_compativel = is.na(ID_AGRAVO) | ID_AGRAVO == "A90",
      
      provavel_operacional = agravo_compativel &
        !(CLASSI_FIN %in% c("5", "13")),
      
      classificacao_10_12 = agravo_compativel &
        CLASSI_FIN %in% c("10", "11", "12"),
      
      classificacao_pendente = provavel_operacional &
        !(CLASSI_FIN %in% c("10", "11", "12")),
      
      fluxo_notificacao = case_when(
        is.na(uf_notificacao_prefixo) ~
          "UF de notificação não identificada pelo código",
        
        uf_notificacao_prefixo == "32" ~
          "Notificação no ES",
        
        TRUE ~ "Notificação em outra UF"
      )
    )
  
  conferencia <- bind_rows(conferencias)
  
  stopifnot(
    all(
      conferencia$registros_lidos ==
        conferencia$registros_agregados
    ),
    sum(contagens$registros) ==
      sum(conferencia$registros_lidos)
  )
  
  # Contagem nacional por município de residência e ano.
  # Códigos originais preservados; DF ainda sem reagregação.
  municipal <- contagens |>
    group_by(ano, ID_MN_RESI) |>
    summarise(
      registros = sum(registros),
      
      casos_provaveis_operacional = sum(
        registros[provavel_operacional]
      ),
      
      registros_classificacao_10_12 = sum(
        registros[classificacao_10_12]
      ),
      
      registros_classificacao_pendente = sum(
        registros[classificacao_pendente]
      ),
      
      .groups = "drop"
    ) |>
    rename(codigo_datasus_original = ID_MN_RESI)
  
  resumo_nacional <- municipal |>
    group_by(ano) |>
    summarise(
      registros = sum(registros),
      casos_provaveis_operacional =
        sum(casos_provaveis_operacional),
      registros_classificacao_10_12 =
        sum(registros_classificacao_10_12),
      .groups = "drop"
    )
  
  # 4. Identificar fluxos envolvendo residentes do ES ---------
  
  fluxos_es <- contagens |>
    filter(uf_residencia_prefixo == "32") |>
    group_by(ano, fluxo_notificacao) |>
    summarise(
      registros = sum(registros),
      
      casos_provaveis_operacional = sum(
        registros[provavel_operacional]
      ),
      
      registros_classificacao_10_12 = sum(
        registros[classificacao_10_12]
      ),
      
      .groups = "drop"
    )
  
  # Preservar também notificações no ES com residência fora
  # do estado ou não identificada pelo prefixo.
  fluxos_envolvendo_es <- contagens |>
    filter(
      uf_residencia_prefixo == "32" |
        uf_notificacao_prefixo == "32"
    ) |>
    group_by(
      ano,
      uf_residencia_prefixo,
      uf_notificacao_prefixo
    ) |>
    summarise(
      registros = sum(registros),
      casos_provaveis_operacional =
        sum(registros[provavel_operacional]),
      .groups = "drop"
    )
  
  # 5. Salvar e validar os novos arquivos ---------------------
  
  salvar_validado <- function(objeto, nome) {
    
    destino <- file.path(pasta_saida, nome)
    objeto <- as.data.frame(objeto)
    
    saveRDS(
      objeto,
      destino,
      version = 2,
      compress = FALSE
    )
    
    teste <- readRDS(destino)
    
    if (!identical(objeto, teste)) {
      stop("Falha na validação do arquivo: ", destino)
    }
  }
  
  salvar_validado(
    contagens,
    "br_40_sinan_contagens_origem_notificacao.rds"
  )
  
  salvar_validado(
    municipal,
    "br_40_sinan_municipal_ano_notificacao.rds"
  )
  
  relatorios <- list(
    br_40_conferencia_arquivos = conferencia,
    br_40_resumo_nacional = resumo_nacional,
    br_40_residentes_es_local_notificacao = fluxos_es,
    br_40_fluxos_envolvendo_es = fluxos_envolvendo_es
  )
  
  for (nome in names(relatorios)) {
    write_excel_csv2(
      relatorios[[nome]],
      file.path(pasta_relatorios, paste0(nome, ".csv"))
    )
  }
  
  writeLines(
    c(
      "ETAPA 40 — PREPARAÇÃO PARA INTEGRAÇÃO NACIONAL",
      paste("Processamento:", Sys.Date()),
      "Fonte: CSV nacionais do SINAN já disponíveis no projeto.",
      "Referência temporal: ano civil de DT_NOTIFIC.",
      "Todos os registros lidos foram preservados em agregados.",
      "Municípios de residência e de notificação preservados.",
      "UF derivada do prefixo: não valida o município completo.",
      "Definição operacional reproduzida da preparação anterior:",
      "agravo A90 ou ausente; excluídas classificações 5 e 13.",
      "Classificações 10, 11 e 12 mantidas também separadamente.",
      "Códigos 0, 8, ausentes e outros não excluídos são sinalizados.",
      "Não houve deduplicação entre arquivos ou entre sistemas.",
      "Não houve soma ou substituição por dados do e-SUS VS.",
      "Não houve compatibilização territorial do DF nesta etapa.",
      "Não houve integração com denominadores nem cálculo de taxas.",
      "Não foram criados zeros para municípios sem registros.",
      "Bases anteriores preservadas.",
      "Ausência de sobreposição não pode ser inferida destes agregados."
    ),
    file.path(pasta_saida, "br_40_notas_metodologicas.txt")
  )
  
  cat("\nCONFERÊNCIA DOS ARQUIVOS\n")
  print(as_tibble(conferencia), n = Inf, width = Inf)
  
  cat("\nCONTAGENS NACIONAIS — ANO CIVIL DA NOTIFICAÇÃO\n")
  print(as_tibble(resumo_nacional), n = Inf, width = Inf)
  
  cat("\nRESIDENTES COM PREFIXO DO ES — LOCAL DE NOTIFICAÇÃO\n")
  print(as_tibble(fluxos_es), n = Inf, width = Inf)
  
  message(
    "\nEtapa 40 concluída.",
    "\nContagens nacionais salvas e leitura dos RDS validada.",
    "\nIntegração entre SINAN e e-SUS VS ainda não realizada."
  )
}

executar_etapa40()