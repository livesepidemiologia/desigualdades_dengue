# ============================================================
# 24 — Compatibilização parcial dos códigos do Distrito Federal
#
# Agrega somente localidades identificadas na fonte consultada.
# Preserva código original, regra e fonte.
# Soma casos ANTES de associar a população.
# Não calcula incidência nem preenche municípios com zero.
# ============================================================

library(tidyverse)

pasta_projeto <- path.expand("~/desigualdades_dengue")

if (!dir.exists(pasta_projeto)) {
  stop("Pasta do projeto não encontrada.")
}

setwd(pasta_projeto)

dir.create(
  "resultados/tabelas",
  recursive = TRUE,
  showWarnings = FALSE
)

# 1. Ler os arquivos ------------------------------------------

arquivo_casos <- paste0(
  "dados_tratados/",
  "dengue_2022_2025_contagem_residencia_original.rds"
)

arquivo_pop <- "dados_tratados/populacao_ms_2022_2025.rds"

if (!file.exists(arquivo_casos) || !file.exists(arquivo_pop)) {
  stop("Confira os arquivos produzidos nas etapas 12 e 22.")
}

message("1/4 — Lendo as contagens e os denominadores...")

casos <- readRDS(arquivo_casos)
pop_original <- readRDS(arquivo_pop)

medidas <- c(
  "registros_no_periodo",
  "casos_provaveis_operacional",
  "registros_classificacao_10_12",
  "provaveis_codigo_8",
  "provaveis_codigo_0",
  "provaveis_classificacao_ausente",
  "provaveis_agravo_ausente"
)

stopifnot(
  all(c("ano", "codigo_datasus", medidas) %in% names(casos)),
  all(
    c(
      "ano", "codigo_datasus", "codigo_ibge",
      "municipio_fonte", "populacao"
    ) %in% names(pop_original)
  )
)

casos <- casos |>
  mutate(
    ano = as.integer(ano),
    codigo_datasus = na_if(
      str_trim(as.character(codigo_datasus)),
      ""
    )
  )

populacao <- pop_original |>
  transmute(
    ano = as.integer(ano),
    codigo_datasus = str_trim(as.character(codigo_datasus)),
    codigo_ibge = as.character(codigo_ibge),
    municipio_fonte,
    populacao,
    presente_na_populacao = TRUE
  )

stopifnot(
  !anyDuplicated(casos[c("ano", "codigo_datasus")]),
  !anyDuplicated(populacao[c("ano", "codigo_datasus")]),
  !anyNA(populacao$codigo_datasus),
  all(vapply(casos[medidas], is.numeric, logical(1))),
  !anyNA(casos[medidas])
)

# Conferir o destino antes de qualquer agregação.
destino_df <- populacao |>
  filter(codigo_datasus == "530010")

stopifnot(
  nrow(destino_df) == 4L,
  setequal(destino_df$ano, 2022:2025),
  all(destino_df$codigo_ibge == "5300108"),
  all(is.finite(destino_df$populacao)),
  all(destino_df$populacao > 0)
)

# 2. Registrar a correspondência documentada -------------------

fonte_df <- paste0(
  "https://bvsms.saude.gov.br/bvs/saudelegis/",
  "sas/2013/ANEXO/anexo_prt0897_09_08_2013.pdf"
)

mapa_df <- tribble(
  ~codigo_original, ~localidade_documentada,
  "539902", "Brazlândia",
  "539903", "Candangolândia",
  "539904", "Ceilândia",
  "539905", "Cruzeiro",
  "539906", "Gama",
  "539907", "Guará",
  "539908", "Lago Norte",
  "539909", "Lago Sul",
  "539910", "Núcleo Bandeirante",
  "539912", "Paranoá",
  "539914", "Planaltina",
  "539915", "Recanto das Emas",
  "539916", "Riacho Fundo I",
  "539918", "Samambaia",
  "539919", "Santa Maria",
  "539920", "São Sebastião",
  "539921", "Sobradinho",
  "539924", "Taguatinga",
  "539926", "Brasília - Asa Sul",
  "539927", "Brasília - Asa Norte"
) |>
  mutate(
    codigo_destino = "530010",
    codigo_ibge_destino = "5300108",
    fonte_identificacao = fonte_df,
    ano_documento = 2013L,
    regra = "Agregação de localidade documentada à unidade Brasília/DF"
  )

stopifnot(!anyDuplicated(mapa_df$codigo_original))

# Não substituir um código que já tenha correspondência direta.
conflitos <- mapa_df |>
  semi_join(
    populacao,
    by = c("codigo_original" = "codigo_datasus")
  )

if (nrow(conflitos) > 0L) {
  print(conflitos, width = Inf)
  stop("Existe conflito entre o mapa de localidades e a população.")
}

write_excel_csv2(
  mapa_df,
  "resultados/tabelas/df_correspondencia_documentada.csv"
)

# 3. Aplicar a regra preservando os códigos originais -----------

message("2/4 — Aplicando a correspondência documentada...")

rastreio <- casos |>
  rename(codigo_original = codigo_datasus) |>
  left_join(
    mapa_df,
    by = "codigo_original",
    relationship = "many-to-one",
    na_matches = "never"
  ) |>
  mutate(
    recodificado_df = !is.na(codigo_destino),
    codigo_datasus = coalesce(
      codigo_destino,
      codigo_original
    ),
    regra_aplicada = if_else(
      recodificado_df,
      "Localidade documentada agregada a Brasília/DF",
      "Código original mantido"
    )
  )

# Somar apenas contagens. A população será associada depois.
contagens <- rastreio |>
  group_by(ano, codigo_datasus) |>
  summarise(
    across(all_of(medidas), sum),
    casos_agregados_localidades_df = sum(
      casos_provaveis_operacional[recodificado_df]
    ),
    .groups = "drop"
  )

# Conferir a conservação de todas as medidas por ano.
antes <- casos |>
  group_by(ano) |>
  summarise(
    across(all_of(medidas), sum),
    .groups = "drop"
  ) |>
  pivot_longer(
    all_of(medidas),
    names_to = "medida",
    values_to = "antes"
  )

depois <- contagens |>
  group_by(ano) |>
  summarise(
    across(all_of(medidas), sum),
    .groups = "drop"
  ) |>
  pivot_longer(
    all_of(medidas),
    names_to = "medida",
    values_to = "depois"
  )

conferencia <- antes |>
  left_join(
    depois,
    by = c("ano", "medida"),
    relationship = "one-to-one"
  ) |>
  mutate(diferenca = depois - antes)

stopifnot(
  !anyNA(conferencia$diferenca),
  all(conferencia$diferenca == 0),
  !anyDuplicated(contagens[c("ano", "codigo_datasus")])
)

# 4. Associar a população uma única vez por município/ano -------

message("3/4 — Integrando a população após a agregação...")

integracao <- contagens |>
  left_join(
    populacao,
    by = c("ano", "codigo_datasus"),
    relationship = "one-to-one",
    na_matches = "never"
  ) |>
  mutate(
    situacao = case_when(
      is.na(codigo_datasus) ~
        "Código de residência ausente",
      
      is.na(presente_na_populacao) ~
        "Código ainda sem correspondência",
      
      is.na(populacao) |
        !is.finite(populacao) |
        populacao <= 0 ~
        "Sem população válida",
      
      TRUE ~ "Correspondência com população válida"
    )
  )

stopifnot(nrow(integracao) == nrow(contagens))

resumo <- integracao |>
  group_by(ano, situacao) |>
  summarise(
    linhas = n(),
    casos = sum(casos_provaveis_operacional),
    .groups = "drop"
  )

pendencias <- integracao |>
  filter(situacao != "Correspondência com população válida") |>
  select(
    ano,
    codigo_datasus,
    casos_provaveis_operacional,
    situacao
  ) |>
  arrange(ano, codigo_datasus)

resumo_df <- integracao |>
  filter(codigo_datasus == "530010") |>
  transmute(
    ano,
    codigo_ibge,
    casos_codigo_direto =
      casos_provaveis_operacional -
      casos_agregados_localidades_df,
    casos_agregados_localidades_df,
    casos_df_apos_agregacao_parcial =
      casos_provaveis_operacional,
    populacao
  )

# 5. Salvar os produtos ----------------------------------------

message("4/4 — Salvando a base e a documentação...")

saveRDS(
  rastreio,
  "dados_tratados/dengue_2022_2025_rastreio_codigos_df.rds"
)

saveRDS(
  integracao,
  "dados_tratados/dengue_populacao_2022_2025_df_parcial.rds"
)

relatorios <- list(
  df_recodificacoes_aplicadas =
    filter(rastreio, recodificado_df),
  df_resumo_agregacao_parcial = resumo_df,
  dengue_populacao_resumo_apos_df = resumo,
  dengue_populacao_pendencias_apos_df = pendencias,
  dengue_populacao_conservacao_contagens_df = conferencia
)

iwalk(relatorios, function(tabela, nome) {
  write_excel_csv2(
    tabela,
    file.path("resultados/tabelas", paste0(nome, ".csv"))
  )
})

writeLines(
  c(
    "ETAPA 24 — COMPATIBILIZAÇÃO PARCIAL DO DISTRITO FEDERAL",
    paste("Fonte histórica de identificação:", fonte_df),
    "Documento de 2013: identifica localidades e respectivos códigos.",
    "Não é um dicionário completo e atualizado do SINAN.",
    "Decisão analítica: agregar as localidades listadas a Brasília/DF.",
    "Destino: DATASUS 530010; IBGE 5300108.",
    "Somente códigos explicitamente listados foram recodificados.",
    "Códigos originais e contagens foram preservados no rastreio.",
    "Códigos não documentados permanecem pendentes.",
    "Contagens agregadas antes da associação à população.",
    "Nenhum denominador foi somado entre localidades.",
    "Nenhuma incidência calculada.",
    "A contagem do DF ainda é parcial enquanto houver pendências."
  ),
  "dados_tratados/df_regras_compatibilizacao_parcial.txt"
)

cat("\nAGREGAÇÃO PARCIAL DO DISTRITO FEDERAL\n")
print(resumo_df, n = Inf, width = Inf)

cat("\nCORRESPONDÊNCIA APÓS A COMPATIBILIZAÇÃO\n")
print(resumo, n = Inf, width = Inf)

cat("\nPENDÊNCIAS RESTANTES\n")
print(pendencias, n = Inf, width = Inf)

message(
  "Etapa 24 concluída. Contagens preservadas e ",
  "compatibilização parcial do DF registrada."
)