# Desigualdades socioambientais na incidência de dengue nos municípios brasileiros, 2022–2025

Código e dados agregados do estudo ecológico sobre desigualdades socioambientais na incidência de dengue nos 5.570 municípios brasileiros entre 2022 e 2025.

> **Artigo:** [referência e DOI após a publicação]
> **DOI deste repositório (Zenodo):** [inserir após o arquivamento]

## Resumo do estudo

Foram analisadas as notificações de dengue do Sistema de Informação de Agravos de Notificação (SINAN), as estimativas populacionais municipais e seis indicadores do Censo Demográfico de 2022 (renda, escolaridade, privações de água, esgotamento e coleta de lixo, e densidade demográfica). O estudo estimou medidas absolutas e relativas de desigualdade (índice angular, SII; índice relativo, RII; índice de concentração, CIX; diferença média absoluta, MAD), um escore de vulnerabilidade socioambiental acumulada, análises espaciais bivariadas (Moran e LISA) e modelos binomiais negativos mistos ajustados por região e ano.

## Estrutura

```
desigualdades_dengue/
├── 01_ ... 81_*.R          Preparação, integração e conferência das bases (ver abaixo)
├── 82_ ... 89_*.R          Análises e produtos do artigo
├── dados_publicos/          Base municipal agregada (gerada pelo script 89)
├── dados_brutos/            NÃO versionado: microdados e arquivos originais
├── dados_tratados/          NÃO versionado: bases intermediárias (.rds)
├── resultados/              Tabelas, mapas e gráficos gerados pelos scripts
├── desigualdades_dengue.Rproj
├── LICENSE
└── CITATION.cff
```

Os scripts usam caminhos relativos à raiz do projeto. Abra o `desigualdades_dengue.Rproj` no RStudio antes de rodá-los.

## Scripts

| Etapas | Conteúdo |
|:--|:--|
| 01 a 13 | Indicadores do Censo 2022 (IBGE) e populações municipais |
| 14 a 22a | Importação e conferência das notificações de dengue (SINAN, 2022 a 2025) |
| 23 a 28 | Integração casos e população, compatibilização de códigos e primeiras taxas |
| 29 a 39 | Conferência da base unificada e tratamento dos dados do Espírito Santo |
| 40 a 48 | Integração nacional das fontes e cenários de classificação dos casos |
| 49 a 60 | Auditoria de classificação, escolaridade e densidade, estratificadores finais (56), municípios sem registros (59) e taxas por grupo (60) |
| 61 a 81 | Análises exploratórias e diagnósticos de modelos (não usados diretamente no artigo) |
| **82** | Medidas-resumo de desigualdade (SII, RII, CIX, MAD), bootstrap, mudança anual e sensibilidade |
| **83** | Figura 1: mapas de incidência (Bayes empírico local) |
| **84** | Mapas bivariados, Moran global e LISA bivariado |
| **85** | Equiplots e evolução do SII e do CIX |
| **86** | Modelos binomiais negativos mistos (associação ajustada) |
| **87** | Tabelas finais do manuscrito |
| **88** | Vulnerabilidade acumulada e tipologia dos municípios |
| **89** | Exportação da base municipal agregada para este repositório |

## Como reproduzir

**Opção 1: a partir dos dados agregados (recomendada).** Os arquivos em `dados_publicos/` contêm o painel município-ano (casos, população e indicadores) usado em todas as análises. Eles permitem refazer as taxas, as medidas de desigualdade e os modelos sem baixar os microdados.

**Opção 2: do início.** Baixe os microdados do SINAN (DATASUS), as estimativas populacionais e as tabelas do Censo 2022, e rode os scripts em ordem numérica. Os scripts 82 a 88 leem as bases intermediárias geradas pelas etapas 56, 59 e 60.

Requisitos: R 4.6.1 e os pacotes `dplyr`, `tidyr`, `tibble`, `MASS`, `glmmTMB`, `sf`, `geobr`, `spdep`, `ggplot2`, `patchwork`, `ggspatial`, `scales` e `gt`.

```r
install.packages(c("dplyr", "tidyr", "tibble", "MASS", "glmmTMB", "sf", "geobr",
                   "spdep", "ggplot2", "patchwork", "ggspatial", "scales", "gt"))
```

## Fontes de dados

| Dado | Fonte | Acesso |
|:--|:--|:--|
| Notificações de dengue, 2022 a 2025 | SINAN, Departamento de Informação e Informática do SUS (DATASUS) | Público |
| Notificações do Espírito Santo | [fonte estadual a informar] | [a informar] |
| População municipal, 2022 a 2025 | RIPSA e CGIAE/SVSA, Ministério da Saúde | Público |
| Indicadores socioambientais | Censo Demográfico 2022, IBGE | Público |
| Malhas municipais e estaduais | IBGE, via pacote `geobr` | Público |

Os microdados do SINAN não são redistribuídos aqui. Os dados de `dados_publicos/` são agregados por município e não permitem identificar indivíduos.

## Uso de inteligência artificial

O assistente Claude (Anthropic) apoiou a elaboração e a revisão dos scripts em R, a formatação de tabelas e figuras e a revisão da redação. Todas as análises foram executadas e conferidas pelos autores.

## Como citar

Use os dados do arquivo `CITATION.cff` ou o botão "Cite this repository" do GitHub.

## Licença

Código: licença MIT. Dados em `dados_publicos/` e figuras: CC BY 4.0. Ver `LICENSE`.

## Contato

David Francisco Vieira Leite, Programa de Pós-Graduação em Medicina Tropical, Universidade de Brasília. [e-mail]
