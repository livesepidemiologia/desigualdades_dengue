# Preparação do projeto: desigualdades e dengue

# 1. Criar as pastas
pastas <- c(
  "dados_brutos",
  "dados_tratados",
  "scripts",
  "resultados/tabelas",
  "resultados/graficos",
  "resultados/mapas"
)

for (pasta in pastas) {
  dir.create(
    pasta,
    recursive = TRUE,
    showWarnings = FALSE
  )
}

# 2. Instalar somente os pacotes que faltam
pacotes <- c(
  "tidyverse",
  "httr2",
  "jsonlite",
  "readxl",
  "janitor",
  "here"
)

instalados <- vapply(
  pacotes,
  requireNamespace,
  logical(1),
  quietly = TRUE
)

if (any(!instalados)) {
  install.packages(
    pacotes[!instalados],
    repos = "https://cloud.r-project.org"
  )
}

# 3. Conferir a instalação
conferencia <- data.frame(
  pacote = pacotes,
  instalado = vapply(
    pacotes,
    requireNamespace,
    logical(1),
    quietly = TRUE
  )
)

print(conferencia)

if (!all(conferencia$instalado)) {
  stop("Algum pacote não foi instalado. Confira as mensagens do Console.")
}

# 4. Registrar o ambiente para reprodução da análise
writeLines(
  capture.output(sessionInfo()),
  "resultados/informacoes_da_sessao.txt"
)

cat("\nPasta do projeto:\n", getwd(), "\n")
cat("\nPreparação concluída. Podemos iniciar a obtenção dos dados.\n")