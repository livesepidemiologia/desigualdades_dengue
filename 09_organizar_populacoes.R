library(tidyverse)

# 1. Ler as populações em conferência
arquivo <- paste0(
  "dados_tratados/",
  "populacao_2024_2025_em_conferencia.rds"
)

if (!file.exists(arquivo)) {
  stop("Execute primeiro o script 08_populacao_2024_2025.R.")
}

populacoes <- readRDS(arquivo)

# 2. Identificar a única ausência que já conferimos
registro_sem_estimativa <- populacoes |>
  filter(
    codigo_ibge == "5101837",
    ano == 2024L,
    trimws(valor_original) == "...",
    is.na(populacao)
  )

stopifnot(nrow(registro_sem_estimativa) == 1L)

# Preservar explicitamente o registro retirado
write_excel_csv2(
  registro_sem_estimativa,
  "resultados/tabelas/populacao_registro_sem_estimativa_2024.csv"
)

# 3. Retirar somente esse registro da tabela de denominadores
populacoes_organizadas <- populacoes |>
  anti_join(
    registro_sem_estimativa |>
      select(codigo_ibge, ano),
    by = c("codigo_ibge", "ano")
  )

# Qualquer outra pendência interrompe a preparação
outras_pendencias <- populacoes_organizadas |>
  filter(
    !populacao_valida |
      is.na(populacao) |
      !is.finite(populacao) |
      populacao <= 0
  )

if (nrow(outras_pendencias) > 0) {
  print(outras_pendencias, n = Inf, width = Inf)
  stop("Existem outras pendências de população a conferir.")
}

stopifnot(
  nrow(populacoes_organizadas) ==
    nrow(distinct(populacoes_organizadas, codigo_ibge, ano))
)

# 4. Salvar os denominadores na geografia de cada ano
# Ainda NÃO são uma base territorial harmonizada.
saveRDS(
  populacoes_organizadas,
  "dados_tratados/populacao_2024_2025_geografia_anual.rds"
)

write_excel_csv2(
  populacoes_organizadas,
  "dados_tratados/populacao_2024_2025_geografia_anual.csv"
)

# 5. Registrar a decisão para reprodução do estudo
writeLines(
  c(
    "Populações municipais de 2024 e 2025: geografia de cada ano.",
    "Fonte: IBGE, tabela 6579; consultas originais em dados_brutos.",
    "Registro 5101837/2024 retirado da tabela de denominadores:",
    "a resposta original contém '...' e não uma população numérica.",
    "O registro foi preservado em resultados/tabelas.",
    "O município 5101837 foi mantido em 2025.",
    "Nenhuma população ausente foi substituída por zero.",
    "Compatibilização territorial entre anos ainda pendente.",
    "Conferir Boa Esperança do Norte e municípios de origem.",
    "A comparação de códigos não detecta todas as mudanças de limites.",
    "População de 2023 ainda pendente."
  ),
  "dados_tratados/notas_populacao_2024_2025.txt"
)

# 6. Mostrar o resumo
resumo <- populacoes_organizadas |>
  group_by(ano) |>
  summarise(
    municipios = n(),
    populacao_total = sum(populacao),
    .groups = "drop"
  )

print(resumo, width = Inf)

message(
  "Populações organizadas e salvas. ",
  "Compatibilização territorial ainda pendente."
)