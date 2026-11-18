# ============================================================
# 31 — Comparar DBF unificado e arquivo público de 2022
# Leitura em blocos; saídas somente agregadas.
# Não altera as bases anteriores.
# ============================================================

library(dplyr)
library(readr)
library(tibble)

arquivo_dbf <- "W:/Arquivos Unificados/DENGN22SI.DBF"

arquivo_campos <- paste0(
  "resultados/tabelas/",
  "unificada_dbf_campos.csv"
)

arquivo_publico <- paste0(
  "dados_tratados/",
  "dengue_2022_campos_selecionados.rds"
)

necessarios <- c(
  arquivo_dbf,
  arquivo_campos,
  arquivo_publico
)

if (!all(file.exists(necessarios))) {
  stop(
    "Arquivos não encontrados:\n",
    paste(necessarios[!file.exists(necessarios)], collapse = "\n")
  )
}

pasta_saida <- "resultados/tabelas"

dir.create(
  pasta_saida,
  recursive = TRUE,
  showWarnings = FALSE
)

numero_bytes <- function(x) {
  sum(as.numeric(x) * 256^(seq_along(x) - 1))
}

limpar <- function(x) {
  x <- trimws(as.character(x))
  x[x == ""] <- NA_character_
  x
}

# 1. Recuperar a ordem e as larguras originais dos campos -------

estrutura <- read.csv2(
  arquivo_campos,
  stringsAsFactors = FALSE,
  check.names = FALSE
)

estrutura <- estrutura[
  estrutura$ano_sugerido == 2022,
]

estrutura$campo <- toupper(estrutura$campo)

selecionados <- c(
  "ID_MN_RESI",
  "CLASSI_FIN",
  "TP_SISTEMA"
)

if (!all(selecionados %in% estrutura$campo)) {
  stop("Campos necessários ausentes no DBF.")
}

if (anyDuplicated(estrutura$campo)) {
  stop("Há campos duplicados na estrutura.")
}

larguras <- as.numeric(estrutura$largura_bytes)

stopifnot(
  all(is.finite(larguras)),
  all(larguras > 0)
)

# O primeiro byte de cada registro é o marcador de exclusão.
estrutura$inicio <- 2 + c(
  0,
  head(cumsum(larguras), -1)
)

estrutura$fim <- estrutura$inicio + larguras - 1

estrutura_selecionada <- estrutura[
  match(selecionados, estrutura$campo),
]

if (!all(estrutura_selecionada$tipo_dbf %in% c("C", "N"))) {
  stop("Há um tipo de campo que precisa de tratamento específico.")
}

# 2. Ler o DBF em blocos --------------------------------------

ler_agregados <- function(arquivo, estrutura_selecionada) {
  
  conexao <- file(arquivo, open = "rb")
  on.exit(close(conexao), add = TRUE)
  
  cabecalho <- readBin(conexao, what = "raw", n = 32L)
  
  if (length(cabecalho) != 32L ||
      as.integer(cabecalho[1]) != 3L) {
    stop("Cabeçalho diferente do formato 0x03 conferido.")
  }
  
  total_registros <- numero_bytes(cabecalho[5:8])
  bytes_cabecalho <- numero_bytes(cabecalho[9:10])
  bytes_registro <- numero_bytes(cabecalho[11:12])
  
  stopifnot(
    total_registros > 0,
    bytes_cabecalho >= 33,
    bytes_registro == sum(larguras) + 1
  )
  
  restante_cabecalho <- readBin(
    conexao,
    what = "raw",
    n = bytes_cabecalho - 32
  )
  
  if (length(restante_cabecalho) != bytes_cabecalho - 32) {
    stop("Cabeçalho incompleto.")
  }
  
  tamanho_bloco <- 25000L
  processados <- 0
  excluidos_dbf <- 0
  indice_bloco <- 0L
  tabelas <- list()
  
  while (processados < total_registros) {
    
    quantidade <- min(
      tamanho_bloco,
      total_registros - processados
    )
    
    quantidade_bytes <- quantidade * bytes_registro
    
    bloco <- readBin(
      conexao,
      what = "raw",
      n = quantidade_bytes
    )
    
    if (length(bloco) != quantidade_bytes) {
      stop("Leitura incompleta após ", processados, " registros.")
    }
    
    matriz <- matrix(
      bloco,
      nrow = bytes_registro,
      ncol = quantidade
    )
    
    marcadores <- as.integer(matriz[1, ])
    
    if (any(!marcadores %in% c(32L, 42L))) {
      stop("Marcador de registro DBF não reconhecido.")
    }
    
    ativos <- marcadores == 32L
    excluidos_dbf <- excluidos_dbf + sum(!ativos)
    
    # Extrair somente os três campos escolhidos.
    colunas <- lapply(
      seq_len(nrow(estrutura_selecionada)),
      function(j) {
        
        campo <- estrutura_selecionada[j, ]
        largura <- campo$largura_bytes
        
        bytes <- as.vector(
          matriz[campo$inicio:campo$fim, , drop = FALSE]
        )
        
        # Campos selecionados são códigos textuais ou numéricos.
        bytes[bytes == as.raw(0)] <- as.raw(32)
        
        texto <- rawToChar(bytes)
        Encoding(texto) <- "bytes"
        
        inicios <- seq.int(
          from = 1L,
          by = largura,
          length.out = quantidade
        )
        
        limpar(substring(
          texto,
          first = inicios,
          last = inicios + largura - 1L
        ))
      }
    )
    
    names(colunas) <- estrutura_selecionada$campo
    dados <- as_tibble(colunas)
    
    indice_bloco <- indice_bloco + 1L
    
    tabelas[[indice_bloco]] <- dados[ativos, ] |>
      count(
        ID_MN_RESI,
        CLASSI_FIN,
        TP_SISTEMA,
        name = "registros"
      )
    
    processados <- processados + quantidade
    
    message(
      "Lidos: ",
      format(processados, big.mark = ".", scientific = FALSE),
      " / ",
      format(total_registros, big.mark = ".", scientific = FALSE)
    )
  }
  
  agregado <- bind_rows(tabelas) |>
    group_by(ID_MN_RESI, CLASSI_FIN, TP_SISTEMA) |>
    summarise(
      registros = sum(registros),
      .groups = "drop"
    )
  
  stopifnot(
    sum(agregado$registros) + excluidos_dbf == total_registros
  )
  
  list(
    dados = agregado,
    total_declarado = total_registros,
    marcados_excluidos = excluidos_dbf
  )
}

message("1/4 — Lendo os campos selecionados do DBF de 2022...")

resultado <- ler_agregados(
  arquivo_dbf,
  estrutura_selecionada
)

unificada <- resultado$dados

# 3. Agregar a base pública pelos mesmos campos ---------------

message("2/4 — Conferindo a base pública de 2022...")

publica <- readRDS(arquivo_publico)

stopifnot(
  all(c("ID_MN_RESI", "CLASSI_FIN") %in% names(publica))
)

total_publica <- nrow(publica)

publica_agregada <- publica |>
  transmute(
    ID_MN_RESI = limpar(ID_MN_RESI),
    CLASSI_FIN = limpar(CLASSI_FIN)
  ) |>
  count(
    ID_MN_RESI,
    CLASSI_FIN,
    name = "registros_publica"
  )

rm(publica)

unificada_agregada <- unificada |>
  group_by(ID_MN_RESI, CLASSI_FIN) |>
  summarise(
    registros_unificada = sum(registros),
    .groups = "drop"
  )

# 4. Comparar distribuições ----------------------------------

message("3/4 — Comparando município e classificação...")

comparacao <- full_join(
  publica_agregada,
  unificada_agregada,
  by = c("ID_MN_RESI", "CLASSI_FIN"),
  na_matches = "na",
  relationship = "one-to-one"
) |>
  mutate(
    registros_publica = coalesce(registros_publica, 0L),
    registros_unificada = coalesce(registros_unificada, 0),
    diferenca = registros_unificada - registros_publica
  )

diferencas <- comparacao |>
  filter(diferenca != 0) |>
  arrange(desc(abs(diferenca)))

sistemas <- unificada |>
  group_by(TP_SISTEMA) |>
  summarise(
    registros = sum(registros),
    .groups = "drop"
  ) |>
  arrange(desc(registros))

# Prefixo de residência: não usar UF de notificação.
sistemas_es <- unificada |>
  filter(substr(ID_MN_RESI, 1, 2) == "32") |>
  group_by(TP_SISTEMA) |>
  summarise(
    registros = sum(registros),
    .groups = "drop"
  )

resumo <- tibble(
  ano = 2022L,
  registros_publica = total_publica,
  registros_declarados_dbf = resultado$total_declarado,
  registros_marcados_excluidos_dbf =
    resultado$marcados_excluidos,
  registros_ativos_dbf = sum(unificada$registros),
  combinacoes_com_diferenca = nrow(diferencas),
  soma_diferencas_absolutas = sum(abs(comparacao$diferenca))
)

# 5. Salvar somente tabelas agregadas -------------------------

message("4/4 — Salvando os resultados agregados...")

relatorios <- list(
  unificada_2022_resumo_comparacao = resumo,
  unificada_2022_comparacao_municipio_classificacao = comparacao,
  unificada_2022_diferencas = diferencas,
  unificada_2022_codigos_tp_sistema = sistemas,
  unificada_2022_es_codigos_tp_sistema = sistemas_es,
  unificada_2022_agregado_municipio_classificacao_sistema =
    unificada
)

for (nome in names(relatorios)) {
  write_excel_csv2(
    relatorios[[nome]],
    file.path(pasta_saida, paste0(nome, ".csv"))
  )
}

cat("\nRESUMO DA COMPARAÇÃO\n")
print(resumo, width = Inf)

cat("\nCÓDIGOS DE TP_SISTEMA — SEM INTERPRETAÇÃO AINDA\n")
print(sistemas, n = Inf, width = Inf)

cat("\nTP_SISTEMA — RESIDÊNCIA COM PREFIXO 32 (ES)\n")
print(sistemas_es, n = Inf, width = Inf)

cat("\nMAIORES DIFERENÇAS POR MUNICÍPIO E CLASSIFICAÇÃO\n")
print(head(diferencas, 20), width = Inf)

message(
  "\nEtapa 31 concluída.",
  "\nIgualdade das contagens agregadas não prova identidade individual.",
  "\nNenhuma base de análise foi substituída."
)