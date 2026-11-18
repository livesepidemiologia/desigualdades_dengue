# ============================================================
# 36b — Exibir os resultados já salvos pela etapa 36
# Não altera as bases nem repete o processamento.
# ============================================================

library(readr)
library(tibble)

exibir_resultados_es <- function() {
  
  pasta <- "resultados/tabelas"
  
  arquivos <- c(
    resumo = "es_36_resumo_anual.csv",
    transicao = "es_36_transicao_anos.csv",
    datas = "es_36_datas_nao_convertidas.csv"
  )
  
  caminhos <- file.path(pasta, unname(arquivos))
  
  if (!all(file.exists(caminhos))) {
    stop(
      "Relatórios não encontrados:\n",
      paste(
        caminhos[!file.exists(caminhos)],
        collapse = "\n"
      )
    )
  }
  
  ler_relatorio <- function(nome) {
    
    tabela <- read_delim(
      file = file.path(pasta, nome),
      delim = ";",
      locale = locale(
        encoding = "UTF-8",
        decimal_mark = ","
      ),
      col_types = cols(.default = col_character()),
      show_col_types = FALSE,
      progress = FALSE,
      lazy = FALSE
    )
    
    if (nrow(problems(tabela)) > 0L) {
      stop("Problema de leitura no relatório: ", nome)
    }
    
    as_tibble(tabela)
  }
  
  resumo <- ler_relatorio(arquivos[["resumo"]])
  transicao <- ler_relatorio(arquivos[["transicao"]])
  datas <- ler_relatorio(arquivos[["datas"]])
  
  cat("\nRESUMO ANUAL — DUAS REFERÊNCIAS TEMPORAIS\n")
  print(resumo, n = Inf, width = Inf)
  
  cat("\nTRANSIÇÃO ENTRE ANOS — PROVÁVEIS OPERACIONAIS DO ES\n")
  print(transicao, n = Inf, width = Inf)
  
  cat("\nDATAS NÃO CONVERTIDAS\n")
  
  if (nrow(datas) == 0L) {
    cat("Nenhum valor preenchido ficou sem conversão.\n")
    cat("Isso não garante que todas as datas sejam plausíveis.\n")
  } else {
    print(datas, n = Inf, width = Inf)
  }
  
  message(
    "\nExibição concluída.",
    "\nOs arquivos da etapa 36 foram preservados."
  )
}

exibir_resultados_es()