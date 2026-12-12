# Painel IPCA — Inflação Brasileira

Relatório reproduzível em [Quarto](https://quarto.org) que analisa o IPCA
(Índice Nacional de Preços ao Consumidor Amplo) com dados direto das APIs
do Banco Central do Brasil e do IBGE.

## Painéis gerados

| Seção | Descrição |
|---|---|
| Variação mensal | Barras dos últimos 24 meses com rótulos individuais |
| Acumulado 12 meses | Linha do IPCA 12m vs. meta CMN com banda ±1,5 p.p. |
| Sazonalidade | Uma linha por ano (2015–atual); ano corrente em destaque |
| Contribuições | Barras horizontais ordenadas por `variação × peso / 100` |

## Fontes de dados

| Dado | API | Série/Tabela |
|---|---|---|
| IPCA mensal | SGS/BCB via `rbcb` | Série 433 |
| Meta de inflação | SGS/BCB via `rbcb` | Série 13521 |
| IPCA por grupos | SIDRA/IBGE via `sidrar` | Tabela 7060 |

## Estrutura do projeto

```
.
├── _quarto.yml            # configuração global do projeto Quarto
├── relatorio_ipca.qmd     # documento principal
├── R/
│   ├── coleta.R           # funções de coleta (BCB + IBGE)
│   ├── tratamento.R       # funções puras de transformação
│   └── graficos.R         # funções ggplot2 + salvar_grafico()
└── README.md
```

Diretórios gerados em build (ignorados pelo Git):

```
_site/      # HTML final
_freeze/    # cache de execução (freeze: auto)
output/     # PNGs exportados por salvar_grafico()
```

## Pré-requisitos

- [R](https://www.r-project.org/) ≥ 4.4
- [Quarto](https://quarto.org/docs/get-started/) ≥ 1.4

Pacotes R necessários (instalados automaticamente na primeira renderização
se ausentes, via `install.packages` no chunk `setup`):

```r
c("rbcb", "sidrar", "dplyr", "tidyr", "lubridate",
  "slider", "ggplot2", "scales", "knitr", "httr")
```

> **Nota:** `rbcb` está no CRAN desde a versão 0.1.14. Caso a instalação
> automática falhe, instale manualmente:
> ```r
> install.packages("rbcb")
> ```

## Como rodar

### Renderização completa (recomendado)

```bash
quarto render
```

Gera `_site/relatorio_ipca.html` (HTML autocontido, sem dependências
externas) e os quatro PNGs em `output/`.

### Renderizar apenas o relatório

```bash
quarto render relatorio_ipca.qmd
```

### Preview com recarregamento automático

```bash
quarto preview relatorio_ipca.qmd
```

### Forçar re-execução dos chunks (ignorar freeze)

```bash
quarto render --cache-refresh
```

### Via RStudio

Abra `relatorio_ipca.qmd` e clique em **Render**, ou use o atalho
`Ctrl + Shift + K`.

## Atualização dos dados

O YAML contém `execute: freeze: auto`, portanto os chunks só são
re-executados quando os arquivos-fonte (`R/*.R`, `relatorio_ipca.qmd`)
são modificados. Para forçar a coleta de dados novos sem alterar o código:

```bash
# Remove o cache de freeze do arquivo e re-executa
rm -rf _freeze/relatorio_ipca
quarto render
```

## Atualização automática (GitHub Actions)

O workflow `.github/workflows/atualizar-relatorio.yml` roda todo dia entre os
dias 8 e 15 do mês, às 12:00 UTC. Ele consulta a série 433 do BCB e só
renderiza o relatório quando o mês de referência publicado for diferente do
que está em `referencia_ipca.txt`. Nesse caso faz o commit de `docs/` e de
`referencia_ipca.txt` no `main`.

Para rodar fora do agendamento, em **Actions → Atualizar relatório IPCA → Run
workflow**, ou pela linha de comando:

```bash
gh workflow run atualizar-relatorio.yml               # só renderiza se houver mês novo
gh workflow run atualizar-relatorio.yml -f forcar=true # renderiza mesmo sem mês novo
```

O relatório local em `docs/` só muda depois de um `git pull`.

### Dependências de sistema

Antes de instalar os pacotes R, o workflow instala `libcurl4-openssl-dev`,
`libssl-dev` e `libxml2-dev`. Quando o Posit Package Manager não tem binário
de um pacote para a imagem do runner, o R compila o pacote do código-fonte e
precisa desses headers. Em dezembro de 2026, com o runner em Ubuntu 26.04, o
pacote `curl` 8.3.0 falhou por falta do libcurl e o render quebrou.

O passo de instalação também verifica se todos os pacotes carregam e para com
erro se algum faltar. Assim a falha aparece na instalação, com o nome do
pacote, e não depois, no meio do render.

## Licença

MIT — veja [LICENSE](LICENSE) para detalhes.
