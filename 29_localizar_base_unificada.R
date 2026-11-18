# ============================================================
# 29 — Localizar os arquivos de dengue na pasta unificada
# Apenas consulta existência, tamanho e data de modificação.
# ============================================================

pasta <- "W:/Arquivos Unificados"

if (!dir.exists(pasta)) {
  stop(
    "A pasta de rede não está acessível pelo R: ", pasta,
    "\nConfira a conexão com a unidade W:."
  )
}

anos <- 2022:2025

nomes <- paste0(
  "DENGN",
  substr(as.character(anos), 3, 4),
  "SI.DBF"
)

caminhos <- file.path(pasta, nomes)
informacoes <- file.info(caminhos)

inventario <- data.frame(
  ano_sugerido = anos,
  arquivo = nomes,
  existe = file.exists(caminhos),
  tamanho_GiB = round(informacoes$size / 1024^3, 2),
  modificacao = as.character(informacoes$mtime),
  caminho = caminhos,
  stringsAsFactors = FALSE
)

cat("\nARQUIVOS DA BASE UNIFICADA\n\n")
print(inventario, row.names = FALSE)

if (!all(inventario$existe)) {
  stop("Há arquivos não encontrados. Confira os nomes e caminhos.")
}

message(
  "\nOs quatro arquivos foram localizados. ",
  "Nenhum registro foi carregado ou alterado."
)