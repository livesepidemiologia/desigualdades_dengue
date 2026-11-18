# Passo a passo: publicar no GitHub e gerar o DOI no Zenodo

## 1. Preparar a pasta (5 min)
1. Copie para a raiz do projeto: README.md, LICENSE, .gitignore, CITATION.cff e 89_exportar_dados_repositorio.R.
2. No RStudio, com o projeto aberto, rode: source("89_exportar_dados_repositorio.R")
3. Confira se a pasta dados_publicos/ foi criada com 3 arquivos CSV.
4. Troque os 0000-0000-0000-0000 do CITATION.cff pelos ORCID reais.

## 2. Criar o repositório no GitHub (10 min)
1. Instale o GitHub Desktop (desktop.github.com) e entre com sua conta.
2. File > Add local repository > escolha a pasta desigualdades_dengue > "create a repository".
3. Nome: desigualdades-dengue-brasil-2022-2025. Deixe "Git ignore" e "License" em None (já temos os arquivos).
4. Confira na lista de alterações que .RData, dados_brutos e dados_tratados NÃO aparecem.
5. Escreva "Versão do artigo submetido" e clique em Commit.
6. Publish repository. Para a RESS (avaliação cega), deixe PRIVADO por enquanto e torne público após o aceite.
   Para a PLOS ONE, pode publicar já como público.

## 3. Gerar o DOI no Zenodo (10 min)
1. Entre em zenodo.org com a conta do GitHub.
2. Menu do usuário > GitHub > ative o repositório (o repositório precisa estar público).
3. No GitHub: Releases > Create a new release > tag v1.0.0 > Publish release.
4. O Zenodo cria o DOI em poucos minutos. Copie o DOI e o selo (badge).

## 4. Atualizar o manuscrito
- PLOS ONE: colocar o link do GitHub e o DOI do Zenodo na seção "Software, reprodutibilidade e disponibilidade de dados" e na Data Availability Statement do sistema.
- RESS: manter "[link e DOI omitidos para avaliação cega]" no manuscrito e informar o link no Formulário de Conformidade com a Ciência Aberta.
- README: colocar o DOI no topo.
