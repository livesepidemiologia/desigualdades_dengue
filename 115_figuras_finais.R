# ============================================================
# 115. Figuras finais do artigo e conferência das etapas 107 a 109 e 116
#
# Refaz as Figuras 1 (116), 2 (107), 3 (109), S1 (108) e S2 (109)
# com os dados da etapa 114 e compara as tabelas dos mapas, do
# Moran e do LISA com as do artigo.
# Para rodar, dê dois cliques em RODAR_FIGURAS.bat.
# ============================================================

executar_etapa115 <- function(tolerancia = 0.01) {
  message("Feche os arquivos de figura, se estiverem abertos.")
  opcoes <- options(device = function(...) grDevices::pdf(NULL))
  on.exit(options(opcoes), add = TRUE)
  pasta_out <- "resultados/conferencia_114"
  dir.create(pasta_out, showWarnings = FALSE, recursive = TRUE)
  marca <- file.path(pasta_out, "figuras_concluidas.txt")
  unlink(marca)

  inicio <- Sys.time()
  for (s in c("107_figura_desigualdades.R", "108_mapas_incidencia_base_unica.R",
              "109_mapas_bivariados_base_unica.R", "116_mapas_por_periodo.R")) {
    message("\nRodando ", s, " (", format(Sys.time(), "%H:%M"), ")")
    source(s, local = new.env(parent = globalenv()), encoding = "UTF-8")
  }

  esperados <- c("resultados/figuras/fig_desigualdades_2014_2025.png",
                 "resultados/figuras/fig_desigualdades_2014_2025.tiff",
                 "resultados/mapas/br_108_figura_mapas_incidencia.tif",
                 "resultados/mapas/br_116_figura_mapas_periodo.tif",
                 "resultados/mapas/br_109_figura2_mapas_bivariados.tif",
                 "resultados/mapas/br_109_suplementar_lisa_bivariado.tif")
  velhos <- esperados[!file.exists(esperados) | file.mtime(esperados) < inicio - 2]
  if (length(velhos) > 0) stop("Não foram refeitas:\n", paste(velhos, collapse = "\n"), call. = FALSE)

  ler <- function(f) utils::read.csv2(f, fileEncoding = "UTF-8", check.names = FALSE)
  nomes <- c("br_108_distribuicao_classes.csv", "br_108_resumo_taxas.csv",
             "br_109_moran_global.csv", "br_109_tabela_bivariada.csv", "br_109_tabela_lisa.csv",
             "br_116_mapas_periodo.csv")
  res <- do.call(rbind, lapply(nomes, function(n) {
    a <- ler(file.path("resultados/referencia_114", n)); b <- ler(file.path("resultados/tabelas", n))
    if (!identical(dim(a), dim(b)) || !identical(names(a), names(b)))
      return(data.frame(tabela = n, situacao = "FORMATO DIFERENTE", maior_diferenca = NA))
    num <- vapply(a, is.numeric, logical(1)) & vapply(b, is.numeric, logical(1))
    texto <- all(vapply(names(a)[!num], function(v) identical(as.character(a[[v]]), as.character(b[[v]])), logical(1)))
    d <- max(0, vapply(names(a)[num], function(v)
      max(0, abs(a[[v]] - b[[v]]) / pmax(1, abs(a[[v]])), na.rm = TRUE), numeric(1)))
    data.frame(tabela = n, situacao = if (texto && d <= tolerancia) "OK" else "DIFERENTE",
               maior_diferenca = signif(d, 3))
  }))
  utils::write.csv2(res, file.path(pasta_out, "br_115_conferencia_figuras.csv"),
                    row.names = FALSE, fileEncoding = "UTF-8")
  message("\nConferência das tabelas dos mapas"); print(res, row.names = FALSE)
  message(if (all(res$situacao == "OK")) "\nCONFERÊNCIA APROVADA." else
    "\nATENÇÃO: há tabelas que não bateram. Mande um print desta tela.")
  writeLines("ok", marca)
  invisible(res)
}
executar_etapa115()
