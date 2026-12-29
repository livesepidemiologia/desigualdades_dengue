# Desigualdades socioambientais e expansão da dengue no Brasil, 2014 a 2025

Código e dados agregados do estudo ecológico com os 5.570 municípios brasileiros.

> **Artigo:** em preparação. A referência será incluída após a publicação.

## O estudo

Analisamos a relação entre condição socioambiental (renda, escolaridade, água, esgotamento e coleta de lixo) e incidência de casos prováveis de dengue. Estimamos o índice angular (SII), o índice relativo (RII) e o índice de concentração (CIX), este separado em parcelas entre as regiões e dentro delas. Ajustamos modelos binomiais negativos mistos por região, ano e urbanização. As internações foram o desfecho secundário.

## Dados

A pasta `dados_publicos/` tem três arquivos:

| Arquivo | Conteúdo |
|:--|:--|
| `base_municipal_dengue_2014_2025.csv` | População, casos, internações, vínculos a planos de saúde e equipes de Saúde da Família por município e ano |
| `indicadores_socioambientais_2010_2022.csv` | Indicadores dos Censos de 2010 e 2022 por município |
| `dicionario_de_dados.csv` | Descrição das variáveis |

Todos os dados são contagens ou proporções por município. Os microdados do SINAN não são redistribuídos aqui.

Boa Esperança do Norte (MT), instalado em 2025, foi somado a Sorriso. As regiões administrativas do Distrito Federal foram reunidas em um único código. O Espírito Santo tem registro incompleto na base nacional de 2020 a 2022.

## Scripts do artigo

Rode na ordem numérica, com o projeto `desigualdades_dengue.Rproj` aberto no RStudio.

| Script | Conteúdo |
|:--|:--|
| 93 | Indicadores de confirmação dos casos |
| 95 | Internações por dengue (SIH/SUS) |
| 96 | População municipal, 2014 a 2025 |
| 97 | Notificações do SINAN, 2014 a 2021 |
| 98 e 98a | Indicadores do Censo de 2010 |
| 99 a 101 | Painel de 2014 a 2025, medidas de desigualdade e primeira decomposição |
| 102 a 104 | Porte do município, vínculos a planos de saúde e população sem plano |
| 105 | Contagem dos casos com critério único em toda a série |
| **106** | **Análise principal: SII, RII, CIX, decomposição, tendência, modelos, escore e tipologia** |
| **107** | **Figura 2: desigualdades por ano** |
| **108** | **Figura S1: mapas de incidência, 2022 a 2025** |
| **109** | **Figura 3 e Figura S2: mapas bivariados, Moran e LISA** |
| **110** | **Internações, com e sem população de planos de saúde** |
| **111** | **Modelos com urbanização e cobertura da Saúde da Família** |
| **112** | **Sensibilidade: tendência, tipologia e dependência espacial** |
| 113 | Exportação dos dados agregados para este repositório |
| **116** | **Figura 1: mapas de incidência por período, 2014 a 2025** |
| 114 e 115 | Reprodução e conferência das etapas 106 a 112 e 116 (`RODAR_ETAPA_114.bat` e `RODAR_FIGURAS.bat`) |

Os scripts 01 a 92 e 94 vêm de etapas anteriores, com dados de 2022 a 2025. Alguns preparam bases usadas depois, como os indicadores do Censo de 2022 (até o 56). Os resultados finais do artigo vêm dos scripts 106 a 112 e 116.

## Resultados

As tabelas do artigo saem dos arquivos `br_106` a `br_112` em `resultados/tabelas/`. As figuras finais estão em `resultados/figuras/` e `resultados/mapas/` (arquivos `br_108`, `br_109` e `br_116`). Os demais arquivos são de versões anteriores.

## Programas

As análises foram feitas no R 4.6.1, com `glmmTMB` 1.1.15.2, `spdep` 1.4.2 e `spatialreg` 1.4.3. Todas as versões estão em `resultados/conferencia_114/br_114_versoes.txt`.

```r
install.packages(c("dplyr", "tidyr", "tibble", "glmmTMB", "sf", "geobr", "spdep",
                   "spatialreg", "ggplot2", "patchwork", "ragg", "scales", "jsonlite",
                   "data.table", "curl", "ggspatial"))
```

## Fontes

| Dado | Fonte |
|:--|:--|
| Notificações de dengue | SINAN, Ministério da Saúde |
| Internações | SIH/SUS, Ministério da Saúde |
| População | RIPSA, publicada pelo DATASUS |
| Indicadores e população urbana | Censos de 2010 e 2022, IBGE |
| Vínculos a planos de saúde | ANS |
| Equipes de Saúde da Família | CNES |
| Malhas municipais e estaduais | IBGE, pelo pacote `geobr` |

## Uso de inteligência artificial

O assistente Claude (Anthropic) apoiou a escrita e a correção dos scripts, a execução preliminar das análises, a formatação das figuras e a redação. Os autores são responsáveis pelo conteúdo.

## Licença e citação

Código: licença MIT. Dados agregados e figuras: CC BY 4.0. Para citar, use o botão "Cite this repository" do GitHub.

## Contato

David Francisco Vieira Leite, Programa de Pós-Graduação em Medicina Tropical, Universidade de Brasília. david.vieiralog@gmail.com
