library(tidyverse)

# 1. Ler as bases salvas
arquivo_base <- paste0(
  "dados_tratados/",
  "base_municipal_2022_com_lixo_agua.rds"
)

arquivo_esgoto <- paste0(
  "dados_tratados/",
  "esgoto_municipal_2022_categorias.rds"
)

if (!file.exists(arquivo_base) || !file.exists(arquivo_esgoto)) {
  stop("Base necessária não encontrada. Confira as etapas 05 e 06.")
}

base <- readRDS(arquivo_base)
esgoto_longo <- readRDS(arquivo_esgoto)

# 2. Identificar as categorias conferidas no IBGE
dicionario <- tribble(
  ~categoria, ~indicador,
  "46292", "dom_esgoto_total",
  "46290", "dom_rede_ou_fossa_ligada",
  "72110", "dom_rede_geral_pluvial",
  "72111", "dom_fossa_septica_ligada",
  "72112", "dom_fossa_septica_nao_ligada",
  "72113", "dom_fossa_rudimentar",
  "72114", "dom_esgoto_rio_lago_mar",
  "72115", "dom_esgoto_outra_forma",
  "92858", "dom_esgoto_vala",
  "92861", "dom_sem_banheiro_sanitario"
)

stopifnot(
  !anyNA(esgoto_longo$valor),
  all(esgoto_longo$valor >= 0),
  !anyNA(esgoto_longo$codigo_ibge),
  nrow(esgoto_longo) ==
    nrow(distinct(esgoto_longo, codigo_ibge, categoria)),
  setequal(esgoto_longo$categoria, dicionario$categoria),
  !anyDuplicated(base$codigo_ibge),
  setequal(base$codigo_ibge, esgoto_longo$codigo_ibge)
)

# 3. Organizar uma linha por município
esgoto <- esgoto_longo |>
  select(codigo_ibge, categoria, valor) |>
  left_join(
    dicionario,
    by = "categoria",
    relationship = "many-to-one"
  ) |>
  select(codigo_ibge, indicador, valor) |>
  pivot_wider(
    names_from = indicador,
    values_from = valor
  )

stopifnot(
  !anyNA(esgoto),
  nrow(esgoto) == nrow(base),
  all(esgoto$dom_esgoto_total > 0)
)

# 4. Conferir as somas para evitar dupla contagem
# A categoria 46290 já reúne 72110 e 72111.
# Portanto, ela não deve ser somada novamente às duas.

conferencia <- esgoto |>
  mutate(
    diferenca_rede =
      dom_rede_ou_fossa_ligada -
      (dom_rede_geral_pluvial + dom_fossa_septica_ligada),
    
    soma_categorias =
      dom_rede_geral_pluvial +
      dom_fossa_septica_ligada +
      dom_fossa_septica_nao_ligada +
      dom_fossa_rudimentar +
      dom_esgoto_rio_lago_mar +
      dom_esgoto_outra_forma +
      dom_esgoto_vala +
      dom_sem_banheiro_sanitario,
    
    diferenca_total = dom_esgoto_total - soma_categorias
  )

inconsistencias <- conferencia |>
  filter(diferenca_rede != 0 | diferenca_total != 0)

dir.create(
  "resultados/tabelas",
  recursive = TRUE,
  showWarnings = FALSE
)

write_excel_csv2(
  inconsistencias,
  "resultados/tabelas/esgoto_inconsistencias_somas.csv"
)

if (nrow(inconsistencias) > 0) {
  print(inconsistencias)
  stop("Há diferenças nas somas. Confira antes de integrar.")
}

# 5. Calcular os indicadores
esgoto <- esgoto |>
  mutate(
    dom_sem_rede_nem_septica =
      dom_fossa_rudimentar +
      dom_esgoto_rio_lago_mar +
      dom_esgoto_outra_forma +
      dom_esgoto_vala +
      dom_sem_banheiro_sanitario,
    
    pct_sem_rede_nem_septica =
      100 * dom_sem_rede_nem_septica / dom_esgoto_total,
    
    pct_rede_ou_fossa_ligada =
      100 * dom_rede_ou_fossa_ligada / dom_esgoto_total,
    
    pct_fossa_septica_nao_ligada =
      100 * dom_fossa_septica_nao_ligada / dom_esgoto_total,
    
    pct_sem_banheiro_sanitario =
      100 * dom_sem_banheiro_sanitario / dom_esgoto_total,
    
    ano_referencia_esgoto = 2022L
  )

percentuais <- esgoto |>
  select(starts_with("pct_"))

stopifnot(
  all(as.matrix(percentuais) >= 0),
  all(as.matrix(percentuais) <= 100),
  all(
    abs(
      esgoto$pct_sem_rede_nem_septica +
        esgoto$pct_rede_ou_fossa_ligada +
        esgoto$pct_fossa_septica_nao_ligada - 100
    ) < 0.000001
  )
)

# 6. Integrar à base municipal
base_integrada <- base |>
  select(
    -any_of(setdiff(names(esgoto), "codigo_ibge"))
  ) |>
  left_join(
    esgoto,
    by = "codigo_ibge",
    relationship = "one-to-one"
  )

stopifnot(
  nrow(base_integrada) == nrow(base),
  !anyNA(base_integrada$pct_sem_rede_nem_septica)
)

# 7. Salvar a base integrada
saveRDS(
  base_integrada,
  "dados_tratados/base_municipal_2022_com_saneamento.rds"
)

write_excel_csv2(
  base_integrada,
  "dados_tratados/base_municipal_2022_com_saneamento.csv"
)

# 8. Registrar a definição do indicador
writeLines(
  c(
    "Indicador: percentual de domicílios sem rede nem fossa séptica/filtro.",
    "Fonte: IBGE, Censo Demográfico 2022, tabela 6805.",
    "Numerador: soma das categorias 72113, 72114, 72115, 92858 e 92861.",
    "Denominador: total de domicílios particulares permanentes ocupados, categoria 46292.",
    "Cálculo: 100 * numerador / denominador.",
    "A categoria 46290 reúne as categorias 72110 e 72111.",
    "Presença de rede não informa se o esgoto recebe tratamento.",
    "Indicador contextual municipal, com referência em 2022."
  ),
  "dados_tratados/definicao_indicador_esgoto_2022.txt"
)

# 9. Mostrar o resultado
print(
  base_integrada |>
    select(
      municipio_uf,
      pct_sem_rede_nem_septica,
      pct_rede_ou_fossa_ligada,
      pct_fossa_septica_nao_ligada
    ) |>
    head(),
  width = Inf
)

cat("\nMunicípios integrados:", nrow(base_integrada))
cat("\nInconsistências nas somas:", nrow(inconsistencias))
cat(
  "\nMunicípios sem o indicador:",
  sum(is.na(base_integrada$pct_sem_rede_nem_septica)),
  "\n"
)

message("Esgotamento integrado e base salva.")