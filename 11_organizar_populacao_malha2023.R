library(tidyverse)
library(readxl)

# 1. Conferir os arquivos necessários
arquivo <- "dados_brutos/ibge_pop2022_malha2023.xls"

arquivo_base <- paste0(
  "dados_tratados/",
  "populacao_municipal_2022.rds"
)

if (!file.exists(arquivo) || !file.exists(arquivo_base)) {
  stop("Confira se os scripts 02 e 10 foram executados.")
}

base_2022 <- readRDS(arquivo_base)

# 2. Ler toda a planilha como texto
bruto <- read_excel(
  arquivo,
  sheet = "Municípios",
  col_names = FALSE,
  col_types = "text",
  .name_repair = "minimal"
)

stopifnot(ncol(bruto) == 5L)

names(bruto) <- c(
  "uf",
  "codigo_uf",
  "codigo_municipio",
  "municipio",
  "valor_original"
)

bruto <- bruto |>
  mutate(
    across(everything(), str_trim),
    linha_planilha = row_number()
  )

# 3. Identificar registros municipais
# As demais linhas são preservadas para consulta das notas.
ufs_validas <- c(
  "RO", "AC", "AM", "RR", "PA", "AP", "TO",
  "MA", "PI", "CE", "RN", "PB", "PE", "AL",
  "SE", "BA", "MG", "ES", "RJ", "SP", "PR",
  "SC", "RS", "MS", "MT", "GO", "DF"
)

linhas_municipais <- bruto |>
  filter(uf %in% ufs_validas)

notas <- bruto |>
  filter(!uf %in% ufs_validas)

write_excel_csv2(
  notas,
  "resultados/tabelas/notas_populacao_malha2023.csv"
)

stopifnot(
  nrow(linhas_municipais) > 0,
  !anyNA(linhas_municipais$codigo_uf),
  !anyNA(linhas_municipais$codigo_municipio),
  all(str_detect(linhas_municipais$codigo_uf, "^[0-9]{2}$")),
  all(str_detect(
    linhas_municipais$codigo_municipio,
    "^[0-9]{1,5}$"
  ))
)

# 4. Montar o código IBGE e tratar a população
populacao_malha2023 <- linhas_municipais |>
  mutate(
    codigo_ibge = paste0(
      codigo_uf,
      str_pad(codigo_municipio, width = 5, pad = "0")
    ),
    
    municipio_uf = paste(municipio, uf, sep = " - "),
    
    # Preservar a indicação de nota, quando houver.
    tem_nota = str_detect(valor_original, "\\("),
    
    # Remover apenas notas numéricas no final: (1), (2) etc.
    valor_sem_nota = str_remove(
      valor_original,
      "(\\s*\\([0-9]+\\))+\\s*$"
    ),
    
    # Aceitar inteiros simples ou com pontos de milhar.
    formato_valido = str_detect(
      valor_sem_nota,
      "^([0-9]+|[0-9]{1,3}(\\.[0-9]{3})+)$"
    ),
    
    populacao = suppressWarnings(
      as.numeric(
        if_else(
          formato_valido,
          str_remove_all(valor_sem_nota, fixed(".")),
          NA_character_
        )
      )
    ),
    
    ano_publicacao = 2023L,
    ano_referencia_populacao = 2022L,
    ano_malha_territorial = 2023L
  )

# 5. Registrar valores que precisam de conferência
pendencias <- populacao_malha2023 |>
  filter(
    is.na(populacao) |
      !is.finite(populacao) |
      populacao <= 0
  )

write_excel_csv2(
  pendencias,
  "resultados/tabelas/pendencias_populacao_malha2023.csv"
)

if (nrow(pendencias) > 0) {
  print(pendencias, n = Inf, width = Inf)
  stop("Há valores pendentes. Nenhuma população foi imputada.")
}

stopifnot(
  !anyDuplicated(populacao_malha2023$codigo_ibge),
  all(str_detect(
    populacao_malha2023$codigo_ibge,
    "^[0-9]{7}$"
  )),
  setequal(
    base_2022$codigo_ibge,
    populacao_malha2023$codigo_ibge
  )
)

# 6. Comparar os valores com a base anterior de 2022
comparacao <- populacao_malha2023 |>
  select(
    codigo_ibge,
    municipio_uf,
    populacao_malha2023 = populacao,
    valor_original,
    tem_nota
  ) |>
  left_join(
    base_2022 |>
      select(
        codigo_ibge,
        populacao_base2022 = populacao
      ),
    by = "codigo_ibge",
    relationship = "one-to-one"
  ) |>
  mutate(
    diferenca = populacao_malha2023 - populacao_base2022
  )

diferencas <- comparacao |>
  filter(diferenca != 0) |>
  arrange(desc(abs(diferenca)))

write_excel_csv2(
  comparacao,
  "resultados/tabelas/comparacao_pop2022_malha2023.csv"
)

# 7. Salvar a base com as referências explícitas
populacao_malha2023 <- populacao_malha2023 |>
  select(
    codigo_ibge,
    municipio_uf,
    populacao,
    ano_publicacao,
    ano_referencia_populacao,
    ano_malha_territorial,
    valor_original,
    tem_nota,
    linha_planilha
  )

saveRDS(
  populacao_malha2023,
  "dados_tratados/populacao_censo2022_malha2023.rds"
)

write_excel_csv2(
  populacao_malha2023,
  "dados_tratados/populacao_censo2022_malha2023.csv"
)

# 8. Mostrar os resultados
cat("\nMunicípios:", nrow(populacao_malha2023))

cat(
  "\nPopulação total:",
  format(
    sum(populacao_malha2023$populacao),
    big.mark = ".",
    decimal.mark = ",",
    scientific = FALSE
  )
)

cat("\nValores pendentes:", nrow(pendencias))

cat(
  "\nMunicípios com diferença em relação à base anterior:",
  nrow(diferencas),
  "\n\n"
)

print(head(populacao_malha2023), width = Inf)

cat("\nMAIORES DIFERENÇAS\n")
print(head(diferencas, 20), width = Inf)

message(
  "Base organizada e salva. ",
  "Referência: população de 2022, malha territorial de 2023."
)