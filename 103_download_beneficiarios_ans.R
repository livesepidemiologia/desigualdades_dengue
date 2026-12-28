# ============================================================
# 103. Beneficiários de planos de assistência médica, 2014-2025
#
# Consulta o ANS TabNet (Beneficiários por Município), competência
# de junho de cada ano, e salva um arquivo por município e ano.
# Confere se a soma dos municípios é igual ao total informado pela ANS.
#
# A ANS conta vínculos: quem tem dois planos aparece duas vezes.
# Tempo estimado: poucos minutos.
# ============================================================

executar_etapa103 <- function(anos = 2014:2025, mes = "06") {

  if (!requireNamespace("curl", quietly = TRUE)) {
    stop('Instale o pacote curl: install.packages("curl")')
  }
  url <- "https://www.ans.gov.br/anstabnet/cgi-bin/tabnet?dados/tabnet_02.def"
  pasta <- "dados_tratados/serie_longa"
  dir.create(pasta, showWarnings = FALSE, recursive = TRUE)

  # O TabNet exige os textos em latin1
  cod <- function(x) {
    b <- charToRaw(iconv(enc2utf8(x), "UTF-8", "latin1"))
    paste(ifelse(b %in% charToRaw(paste0(c(letters, LETTERS, 0:9, "_", ".", "-"), collapse = "")),
                 rawToChar(b, multiple = TRUE), paste0("%", toupper(as.character(b)))),
          collapse = "")
  }
  filtros <- c("SSexo", "SFaixa_etária", "SFaixa_etária-Reajuste",
               "STipo_de_contratação", "SÉpoca_de_Contratação", "SSegmentação",
               "SSegmentação_grupo", "SUF", "SGrande_Região", "SCapital",
               "SReg._Metropolitana", "SMicrorregião", "SMunicípio")

  consultar <- function(ano) {
    campos <- c(
      "Linha" = "Município", "Coluna" = "--Não-Ativa--",
      "Incremento" = "Assistência_Médica",
      "Arquivos" = sprintf("tb_bb_%02d%s.dbf", ano %% 100, mes),
      setNames(rep("TODAS_AS_CATEGORIAS__", length(filtros)), filtros),
      "formato" = "prn", "mostre" = "Mostra"
    )
    corpo <- paste(vapply(names(campos), cod, ""), vapply(campos, cod, ""),
                   sep = "=", collapse = "&")
    h <- curl::new_handle()
    curl::handle_setopt(h, copypostfields = corpo, timeout = 180)
    curl::handle_setheaders(h, "Content-Type" = "application/x-www-form-urlencoded")
    r <- curl::curl_fetch_memory(url, handle = h)
    if (r$status_code != 200) stop("a ANS respondeu com o código ", r$status_code)
    txt <- iconv(rawToChar(r$content), "latin1", "UTF-8")
    linhas <- strsplit(txt, "\r?\n")[[1]]
    m <- grep('^"[0-9]{6}[ -].*";([0-9]+|-)$', linhas, value = TRUE)
    total <- as.numeric(sub('^"Total";', "", grep('^"Total";', linhas, value = TRUE)))
    if (length(m) < 5570 || length(total) != 1) stop("resposta inesperada da ANS")
    v <- sub('.*;', "", m)
    d <- data.frame(cod6 = substr(m, 2, 7), ano = as.integer(ano),
                    beneficiarios = as.numeric(ifelse(v == "-", "0", v)))
    if (sum(d$beneficiarios) != total) stop("a soma não bate com o total da ANS")
    d
  }

  res <- list()
  for (a in anos) {
    for (tentativa in 1:3) {
      d <- tryCatch(consultar(a), error = function(e) {
        message("   ", a, ": ", conditionMessage(e)); NULL
      })
      if (!is.null(d)) break
      Sys.sleep(5)
    }
    if (is.null(d)) stop("Não foi possível baixar ", a, ". Rode o script de novo.")
    message(a, ": ", nrow(d), " municípios e códigos, ",
            format(sum(d$beneficiarios), big.mark = ".", decimal.mark = ","), " vínculos")
    res[[as.character(a)]] <- d
  }
  res <- do.call(rbind, res)
  rownames(res) <- NULL
  saveRDS(list(beneficiarios = res, consultado_em = Sys.time(),
               notas = c("ANS TabNet, Beneficiários por Município, assistência médica.",
                         paste0("Competência ", mes, " de cada ano. Conta vínculos, não pessoas."))),
          file.path(pasta, "br_103_beneficiarios_ans.rds"))
  message("\nPronto. Salvo em ", file.path(pasta, "br_103_beneficiarios_ans.rds"))
  invisible(NULL)
}

executar_etapa103()
