# ============================================================
# 21 — Conferir ano civil e ano epidemiológico
# ============================================================
# Lê somente seis colunas dos CSVs originais.
# Processa um arquivo por vez.
# Não exclui, une ou deduplica registros individuais.
# ============================================================

library(tidyverse)

pasta_saida <- "resultados/tabelas"

dir.create(
  pasta_saida,
  recursive = TRUE,
  showWarnings = FALSE
)

anos <- 2022:2025

campos <- c(
  "NU_ANO",
  "DT_NOTIFIC",
  "DT_SIN_PRI",
  "SEM_NOT",
  "SEM_PRI",
  "CLASSI_FIN"
)

resumos <- vector("list", length(anos))
detalhes <- vector("list", length(anos))
fora_ano_civil <- vector("list", length(anos))

# 1. Função para validar apenas datas distintas

mapear_datas <- function(valores) {
  
  valores <- unique(valores)
  texto <- str_trim(valores)
  
  formato <- (
    !is.na(texto) &
      str_detect(texto, "^[0-9]{4}-[0-9]{2}-[0-9]{2}$")
  )
  
  datas <- rep(as.Date(NA_character_), length(texto))
  
  datas[formato] <- suppressWarnings(
    as.Date(texto[formato], format = "%Y-%m-%d")
  )
  
  valida <- (
    formato &
      !is.na(datas) &
      coalesce(
        format(datas, "%Y-%m-%d") == texto,
        FALSE
      )
  )
  
  datas[!valida] <- as.Date(NA_character_)
  
  tibble(
    valor_original = valores,
    data = datas,
    ano_civil = lubridate::year(datas),
    ano_epi = lubridate::epiyear(datas),
    semana_epi = lubridate::epiweek(datas)
  )
}

# 2. Processar cada arquivo separadamente

for (i in seq_along(anos)) {
  
  ano_atual <- anos[[i]]
  
  message(
    "Processando ", ano_atual,
    " — arquivo ", i, " de ", length(anos), "..."
  )
  
  pasta_ano <- file.path(
    "dados_brutos/dengue",
    as.character(ano_atual)
  )
  
  arquivos <- list.files(
    pasta_ano,
    pattern = "\\.csv$",
    full.names = TRUE,
    recursive = TRUE,
    ignore.case = TRUE
  )
  
  if (length(arquivos) != 1L) {
    stop("Era esperado um único CSV em: ", pasta_ano)
  }
  
  cabecalho <- read_delim(
    arquivos[[1]],
    delim = NULL,
    n_max = 0,
    col_types = cols(.default = col_character()),
    name_repair = "minimal",
    show_col_types = FALSE
  )
  
  originais <- names(cabecalho)
  padronizados <- toupper(trimws(originais))
  
  if (
    anyDuplicated(padronizados) > 0L ||
    !all(campos %in% padronizados)
  ) {
    stop("Confira as colunas do arquivo de ", ano_atual)
  }
  
  selecionadas <- originais[match(campos, padronizados)]
  
  dados <- read_delim(
    arquivos[[1]],
    delim = NULL,
    col_select = all_of(selecionadas),
    col_types = cols(.default = col_character()),
    locale = locale(encoding = "UTF-8"),
    trim_ws = TRUE,
    name_repair = "minimal",
    show_col_types = FALSE,
    progress = TRUE,
    num_threads = 1
  )
  
  names(dados) <- toupper(trimws(names(dados)))
  
  problemas <- problems(dados)
  
  if (nrow(problemas) > 0L) {
    
    write_excel_csv2(
      problemas,
      file.path(
        pasta_saida,
        paste0("dengue_", ano_atual, "_erros_auditoria_temporal.csv")
      )
    )
    
    stop("Há problemas de leitura no arquivo de ", ano_atual)
  }
  
  total_original <- nrow(dados)
  
  # Resumir combinações antes de converter datas.
  contagens <- dados |>
    count(
      NU_ANO,
      DT_NOTIFIC,
      DT_SIN_PRI,
      SEM_NOT,
      SEM_PRI,
      CLASSI_FIN,
      name = "registros"
    )
  
  rm(dados)
  invisible(gc())
  
  mapa_sintomas <- mapear_datas(contagens$DT_SIN_PRI) |>
    rename(
      DT_SIN_PRI = valor_original,
      data_sintomas = data,
      ano_civil_sintomas = ano_civil,
      ano_epi_sintomas = ano_epi,
      semana_epi_sintomas = semana_epi
    )
  
  mapa_notificacao <- mapear_datas(contagens$DT_NOTIFIC) |>
    rename(
      DT_NOTIFIC = valor_original,
      data_notificacao = data,
      ano_civil_notificacao = ano_civil,
      ano_epi_notificacao = ano_epi,
      semana_epi_notificacao = semana_epi
    )
  
  auditoria <- contagens |>
    left_join(
      mapa_sintomas,
      by = "DT_SIN_PRI",
      relationship = "many-to-one"
    ) |>
    left_join(
      mapa_notificacao,
      by = "DT_NOTIFIC",
      relationship = "many-to-one"
    ) |>
    mutate(
      ano_arquivo = ano_atual,
      .before = 1
    )
  
  stopifnot(
    sum(auditoria$registros) == total_original
  )
  
  # Resumo por referências anuais.
  resumos[[i]] <- auditoria |>
    group_by(
      ano_arquivo,
      NU_ANO,
      ano_civil_sintomas,
      ano_epi_sintomas
    ) |>
    summarise(
      registros = sum(registros),
      .groups = "drop"
    )
  
  # Conferência das datas fora do ano civil do arquivo.
  fora_ano_civil[[i]] <- auditoria |>
    filter(
      is.na(ano_civil_sintomas) |
        ano_civil_sintomas != ano_arquivo
    ) |>
    group_by(
      ano_arquivo,
      DT_SIN_PRI,
      ano_civil_sintomas,
      ano_epi_sintomas,
      semana_epi_sintomas,
      SEM_PRI
    ) |>
    summarise(
      registros = sum(registros),
      .groups = "drop"
    )
  
  detalhes[[i]] <- auditoria
  
  message(
    "   Conferido: ",
    format(
      total_original,
      big.mark = ".",
      decimal.mark = ",",
      scientific = FALSE
    ),
    " registros."
  )
}

# 3. Reunir somente as tabelas de auditoria agregadas

resumo_anos <- bind_rows(resumos)
datas_fora_ano <- bind_rows(fora_ano_civil)
auditoria_temporal <- bind_rows(detalhes)

conferencia <- auditoria_temporal |>
  group_by(ano_arquivo) |>
  summarise(
    total_registros = sum(registros),
    
    sintomas_no_ano_civil = sum(
      registros[
        !is.na(ano_civil_sintomas) &
          ano_civil_sintomas == ano_arquivo
      ]
    ),
    
    sintomas_no_ano_epidemiologico = sum(
      registros[
        !is.na(ano_epi_sintomas) &
          ano_epi_sintomas == ano_arquivo
      ]
    ),
    
    sintomas_sem_data_valida = sum(
      registros[is.na(data_sintomas)]
    ),
    
    .groups = "drop"
  )

# 4. Salvar os relatórios

write_excel_csv2(
  conferencia,
  file.path(
    pasta_saida,
    "dengue_2022_2025_conferencia_ano_epidemiologico.csv"
  )
)

write_excel_csv2(
  resumo_anos,
  file.path(
    pasta_saida,
    "dengue_2022_2025_cruzamento_anos.csv"
  )
)

write_excel_csv2(
  datas_fora_ano,
  file.path(
    pasta_saida,
    "dengue_2022_2025_datas_fora_ano_civil.csv"
  )
)

saveRDS(
  auditoria_temporal,
  file.path(
    pasta_saida,
    "dengue_2022_2025_auditoria_temporal.rds"
  )
)

# 5. Mostrar resultados

cat("\nCOMPARAÇÃO: ANO CIVIL × ANO EPIDEMIOLÓGICO\n")
print(conferencia, n = Inf, width = Inf)

cat("\nCRUZAMENTO COM NU_ANO\n")
print(resumo_anos, n = Inf, width = Inf)

cat("\nDATAS DOS SINTOMAS FORA DO ANO CIVIL DO ARQUIVO\n")
print(datas_fora_ano, n = 60, width = Inf)

message(
  "Auditoria temporal concluída. ",
  "Nenhum registro individual foi excluído ou deduplicado."
)
