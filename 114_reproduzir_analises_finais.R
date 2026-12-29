# ============================================================
# 114. Reproduzir as análises finais e conferir com o artigo
#
# Não rode este arquivo no RStudio: dê dois cliques em RODAR_ETAPA_114.bat.
# O .bat abre um R novo para cada modelo e, se o R cair, continua sozinho
# de onde parou.
#
# 1. Confere pacotes e arquivos.
# 2. Roda as etapas 106, 108, 110, 111 e 112 e confere, ao fim de cada
#    uma, se o arquivo de saída foi mesmo gerado.
# 3. Compara as tabelas geradas com as do artigo, que estão em
#    resultados/referencia_114.
# 4. Grava as versões do R e dos pacotes.
#
# Códigos de saída usados pelo .bat: 10 = salvou um modelo, há mais;
# 0 = terminou (com o arquivo concluido.txt); outros = erro ou queda.
# ============================================================

executar_etapa114 <- function(tolerancia = 0.01) {

  sl <- "dados_tratados/serie_longa"
  etapas <- c(
    "106_analise_final_2014_2025.R" = file.path(sl, "br_106_analise_final.rds"),
    "108_mapas_incidencia_base_unica.R" = "dados_tratados/integracao_nacional/br_108_mapas_incidencia.rds",
    "110_internacoes_final.R" = file.path(sl, "br_110_internacoes_final.rds"),
    "111_modelos_urbanizacao.R" = file.path(sl, "br_111_modelos_urbanizacao.rds"),
    "112_sensibilidade_espacial_tendencia.R" = file.path(sl, "br_112_sensibilidade.rds"))
  scripts <- names(etapas)
  pasta_tab <- "resultados/tabelas"
  pasta_ref <- "resultados/referencia_114"
  pasta_out <- "resultados/conferencia_114"

  message("1. Conferindo pacotes e arquivos...")
  pacotes <- c("dplyr", "tidyr", "tibble", "glmmTMB", "spdep", "spatialreg", "sf",
               "ggplot2", "patchwork", "ragg", "scales")
  faltam <- pacotes[!vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)]
  if (length(faltam) > 0) {
    stop("Instale antes:\ninstall.packages(c(",
         paste0("\"", faltam, "\"", collapse = ", "), "))", call. = FALSE)
  }
  arquivos <- c(scripts, pasta_ref,
    file.path(sl, c("br_96_populacao_ms_2014_2025.rds", "br_101_painel_corrigido_2014_2025.rds",
                    "br_103_beneficiarios_ans.rds", "br_105_sinan_criterio_unico_2014_2025.rds")),
    "dados_tratados/integracao_nacional/br_95_sih_dengue.rds",
    "dados_brutos/situacao_domicilio/populacao_urbana_2010_2022.csv",
    "dados_brutos/cnes/equipes_saude_familia_junho_2014_2025.csv",
    "dados_brutos/malhas/geobr_municipios_2022.rds",
    "dados_brutos/malhas/geobr_ufs_2020.rds",
    "dados_brutos/malhas/vizinhos_rainha_municipios_2022.rds")
  if (any(!file.exists(arquivos))) {
    stop("Faltam:\n", paste(arquivos[!file.exists(arquivos)], collapse = "\n"),
         "\nPasta atual: ", getwd(), call. = FALSE)
  }
  estado <- file.path(pasta_out, "estado")
  dir.create(estado, showWarnings = FALSE, recursive = TRUE)
  concluido <- file.path(pasta_out, "concluido.txt")
  unlink(concluido)
  # Hora em que esta conferência começou: vale para todas as retomadas
  arq_inicio <- file.path(estado, "inicio.rds")
  if (!file.exists(arq_inicio)) base::saveRDS(Sys.time(), arq_inicio)
  inicio <- readRDS(arq_inicio)

  # Teste rápido do modelo espacial, para não descobrir um erro só no fim
  viz <- readRDS("dados_brutos/malhas/vizinhos_rainha_municipios_2022.rds")
  lw <- spdep::nb2listw(viz$nb, style = "W", zero.policy = TRUE)
  x <- sin(seq_along(viz$nb)); y <- x + cos(3 * seq_along(viz$nb))
  teste <- suppressWarnings(spatialreg::errorsarlm(
    y ~ x, data = data.frame(x, y), listw = lw, method = "Matrix", zero.policy = TRUE))
  stopifnot(is.finite(teste$lambda))
  rm(viz, lw, x, y, teste)
  message("   Tudo certo.")

  # Os gráficos vão direto para arquivo, sem usar a aba Plots do RStudio
  opcoes <- options(device = function(...) grDevices::pdf(NULL))
  on.exit(options(opcoes), add = TRUE)

  # Um modelo por R: ao salvar um modelo novo em etapaNNN_cache, encerra
  # com o código 10, e o .bat abre um R novo para o próximo.
  um_por_vez <- nzchar(Sys.getenv("ETAPA114_UM_POR_VEZ"))
  salvar_e_sair <- function(object, file = "", ...) {
    novo <- grepl("etapa[0-9]+_cache", file) && !file.exists(file)
    base::saveRDS(object, file, ...)
    if (um_por_vez && novo) {
      message("   Salvo: ", basename(dirname(file)), "/", basename(file), " (", format(Sys.time(), "%H:%M"), ")")
      quit(save = "no", status = 10, runLast = FALSE)
    }
    invisible(NULL)
  }

  for (s in scripts) {
    feito <- file.path(estado, paste0(s, ".ok"))
    if (file.exists(feito)) next
    ini <- Sys.time()
    message("\n2. Rodando ", s, " (", format(ini, "%H:%M"), ")")
    ambiente <- new.env(parent = globalenv())
    ambiente$saveRDS <- salvar_e_sair
    source(s, local = ambiente, encoding = "UTF-8")
    saida <- etapas[[s]]
    if (!file.exists(saida) || file.mtime(saida) < ini - 2) {
      stop("A etapa ", s, " terminou sem gerar ", saida, ". Mande um print.", call. = FALSE)
    }
    message("   Etapa concluída em ",
            round(as.numeric(difftime(Sys.time(), ini, units = "mins")), 1), " min.")
    file.create(feito)
    invisible(gc())
  }

  message("\n3. Comparando com as tabelas do artigo...")
  ler <- function(f) utils::read.csv2(f, fileEncoding = "UTF-8", check.names = FALSE)
  comparar <- function(nome) {
    novo <- file.path(pasta_tab, nome)
    linha <- function(situacao, dif = NA) data.frame(
      tabela = nome, situacao = situacao, maior_diferenca = dif)
    if (!file.exists(novo)) return(linha("NÃO GERADA"))
    if (file.mtime(novo) < inicio - 2) return(linha("NÃO REFEITA NESTA RODADA"))
    a <- ler(file.path(pasta_ref, nome)); b <- ler(novo)
    if (!identical(dim(a), dim(b)) || !identical(names(a), names(b))) return(linha("FORMATO DIFERENTE"))
    num <- vapply(a, is.numeric, logical(1)) & vapply(b, is.numeric, logical(1))
    txt_ok <- all(vapply(names(a)[!num], function(v) identical(as.character(a[[v]]), as.character(b[[v]])), logical(1)))
    if (!txt_ok) return(linha("TEXTO DIFERENTE"))
    d <- vapply(names(a)[num], function(v) {
      if (!identical(is.na(a[[v]]), is.na(b[[v]]))) return(Inf)
      x <- abs(a[[v]] - b[[v]]) / pmax(1, abs(a[[v]]))
      x[is.na(a[[v]])] <- 0
      x[is.nan(x)] <- 0
      max(x, 0)
    }, numeric(1))
    dif <- max(d, 0)
    linha(if (dif <= tolerancia) "OK" else "DIFERENTE", dif)
  }
  res <- do.call(rbind, lapply(list.files(pasta_ref, pattern = "^br_1(06|08|10|11|12)_.*[.]csv$"), comparar))
  res$maior_diferenca <- signif(res$maior_diferenca, 3)
  utils::write.csv2(res, file.path(pasta_out, "br_114_conferencia.csv"),
                    row.names = FALSE, fileEncoding = "UTF-8")
  print(res, row.names = FALSE)

  versoes <- c(R.version.string,
    vapply(pacotes, function(p) paste(p, as.character(utils::packageVersion(p))), character(1)),
    paste("Sistema:", utils::sessionInfo()$running),
    paste("Rodado em:", format(Sys.time(), "%Y-%m-%d %H:%M")))
  writeLines(enc2utf8(versoes), file.path(pasta_out, "br_114_versoes.txt"), useBytes = TRUE)
  message("\n4. Versões usadas"); cat(versoes, sep = "\n")

  unlink(estado, recursive = TRUE)
  writeLines(if (all(res$situacao == "OK")) "APROVADA" else "COM DIFERENCAS", concluido)
  if (all(res$situacao == "OK")) {
    message("\nCONFERÊNCIA APROVADA: todas as tabelas batem com as do artigo.")
  } else {
    message("\nATENÇÃO: há tabelas que não bateram. Mande um print desta tela.")
  }
  invisible(res)
}
executar_etapa114()
