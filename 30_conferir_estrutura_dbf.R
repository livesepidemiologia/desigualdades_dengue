# ============================================================
# 30 — Conferir a estrutura dos DBFs da pasta unificada
# Lê somente cabeçalhos. Não lê os registros individuais.
# Não modifica os arquivos originais.
# ============================================================

pasta <- "W:/Arquivos Unificados"

if (!dir.exists(pasta)) {
  stop("Pasta de rede indisponível: ", pasta)
}

anos <- 2022:2025

arquivos <- file.path(
  pasta,
  paste0("DENGN", substr(as.character(anos), 3, 4), "SI.DBF")
)

if (!all(file.exists(arquivos))) {
  stop("Um ou mais arquivos não foram encontrados.")
}

dir.create(
  "resultados/tabelas",
  recursive = TRUE,
  showWarnings = FALSE
)

# Converter bytes sem sinal para número.
numero_bytes <- function(x) {
  sum(as.numeric(x) * 256^(seq_along(x) - 1))
}

ler_cabecalho <- function(arquivo, ano) {
  
  message("Conferindo estrutura: ", basename(arquivo))
  
  conexao <- file(arquivo, open = "rb")
  on.exit(close(conexao), add = TRUE)
  
  inicio <- readBin(conexao, what = "raw", n = 32L)
  
  if (length(inicio) != 32L) {
    stop("Cabeçalho incompleto: ", arquivo)
  }
  
  versao <- as.integer(inicio[1])
  
  # Formatos com descritores tradicionais de 32 bytes.
  versoes_aceitas <- c(
    0x03, 0x83, 0x04, 0x8B, 0xF5,
    0x30, 0x31, 0x32
  )
  
  if (!versao %in% versoes_aceitas) {
    stop(
      "Versão DBF precisa de conferência: ",
      sprintf("0x%02X", versao),
      " — ", basename(arquivo)
    )
  }
  
  registros <- numero_bytes(inicio[5:8])
  tamanho_cabecalho <- numero_bytes(inicio[9:10])
  tamanho_registro <- numero_bytes(inicio[11:12])
  
  if (tamanho_cabecalho < 33 || tamanho_registro < 1) {
    stop("Tamanhos inválidos no cabeçalho: ", arquivo)
  }
  
  restante <- readBin(
    conexao,
    what = "raw",
    n = tamanho_cabecalho - 32
  )
  
  if (length(restante) != tamanho_cabecalho - 32) {
    stop("Não foi possível ler o cabeçalho completo.")
  }
  
  campos <- list()
  posicao <- 1L
  terminou <- FALSE
  
  while (posicao <= length(restante)) {
    
    if (as.integer(restante[posicao]) == 13L) {
      terminou <- TRUE
      break
    }
    
    if (posicao + 31L > length(restante)) {
      stop("Descritor de campo incompleto: ", arquivo)
    }
    
    descritor <- restante[posicao:(posicao + 31L)]
    
    nome_raw <- descritor[1:11]
    zeros <- which(nome_raw == as.raw(0))
    
    if (length(zeros) > 0L) {
      nome_raw <- nome_raw[seq_len(zeros[1] - 1L)]
    }
    
    nome <- trimws(rawToChar(nome_raw))
    
    if (!nzchar(nome)) {
      stop("Campo sem nome no cabeçalho: ", arquivo)
    }
    
    campos[[length(campos) + 1L]] <- data.frame(
      ano_sugerido = ano,
      campo = nome,
      tipo_dbf = rawToChar(descritor[12]),
      largura_bytes = as.integer(descritor[17]),
      casas_decimais = as.integer(descritor[18]),
      stringsAsFactors = FALSE
    )
    
    posicao <- posicao + 32L
  }
  
  if (!terminou || length(campos) == 0L) {
    stop("Estrutura do cabeçalho não reconhecida: ", arquivo)
  }
  
  tabela_campos <- do.call(rbind, campos)
  
  if (anyDuplicated(toupper(tabela_campos$campo))) {
    stop("Existem nomes de campos duplicados: ", arquivo)
  }
  
  tamanho_real <- file.info(arquivo)$size
  
  tamanho_minimo <- tamanho_cabecalho +
    registros * tamanho_registro
  
  if (tamanho_real < tamanho_minimo) {
    stop(
      "Arquivo menor do que o tamanho declarado pelo cabeçalho: ",
      basename(arquivo)
    )
  }
  
  resumo <- data.frame(
    ano_sugerido = ano,
    arquivo = basename(arquivo),
    versao_dbf = sprintf("0x%02X", versao),
    registros_declarados = registros,
    quantidade_campos = nrow(tabela_campos),
    bytes_por_registro = tamanho_registro,
    largura_campos_mais_marcador =
      sum(tabela_campos$largura_bytes) + 1,
    bytes_extras_final = tamanho_real - tamanho_minimo,
    stringsAsFactors = FALSE
  )
  
  list(resumo = resumo, campos = tabela_campos)
}

# Ler um cabeçalho de cada vez.
resultados <- lapply(seq_along(anos), function(i) {
  ler_cabecalho(arquivos[i], anos[i])
})

resumo <- do.call(
  rbind,
  lapply(resultados, function(x) x$resumo)
)

campos <- do.call(
  rbind,
  lapply(resultados, function(x) x$campos)
)

# Matriz com a presença de cada campo por arquivo.
presenca <- as.data.frame.matrix(
  table(campos$campo, campos$ano_sugerido)
)

presenca <- data.frame(
  campo = rownames(presenca),
  presenca,
  row.names = NULL,
  check.names = FALSE
)

# Salvar somente metadados.
write.csv2(
  resumo,
  "resultados/tabelas/unificada_dbf_resumo_estrutura.csv",
  row.names = FALSE
)

write.csv2(
  campos,
  "resultados/tabelas/unificada_dbf_campos.csv",
  row.names = FALSE
)

write.csv2(
  presenca,
  "resultados/tabelas/unificada_dbf_presenca_campos.csv",
  row.names = FALSE
)

cat("\nRESUMO DOS CABEÇALHOS\n\n")
print(resumo, row.names = FALSE)

cat("\nCAMPOS DISPONÍVEIS POR ANO: 1 = PRESENTE; 0 = AUSENTE\n\n")
print(presenca, row.names = FALSE)

message(
  "\nConferência concluída. Apenas cabeçalhos foram lidos.",
  "\nA cobertura e a inclusão do e-SUS VS ainda precisam ser verificadas."
)
