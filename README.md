# Monitoramento de ônibus — São Paulo (SPTrans / Olho Vivo)

Ferramentas em R para verificar se as partidas programadas das linhas de ônibus de
São Paulo foram de fato realizadas. O repositório tem duas partes:

- **coletas**: quatro processos que guardam, de forma contínua ou diária, os dados
  públicos da SPTrans (posições GPS, programação das linhas e GTFS);
- **pipeline de auditoria** (`projeto_onibus/`): reconstrói as viagens realizadas a
  partir do GPS e estima a passagem por cada ponto. Depois compara as partidas
  observadas com as programadas (IPP, ±3 min; ICV) e gera relatórios por linha e
  um app Shiny para auditoria visual.

## Coletas

| coleta | frequência | fonte | pasta | gravado em (padrão) |
|---|---|---|---|---|
| GPS dos ônibus em circulação | a cada 30 s | API Olho Vivo `/Posicao` | `coleta_gps_olho_vivo/` | `/home/livre/zz_olho_vivo_parquet_gabinete/AAAAMM/` |
| GPS dos ônibus nas garagens | a cada 5 min | API Olho Vivo `/Posicao/Garagem` | `coleta_gps_olho_vivo/` | `/home/livre/zz_olho_vivo_parquet_gabinete/collect_garagem/` |
| Programação das linhas | diária, 05:00 | API de itinerários da SPTrans | `coleta_horarios_programados/` | `/home/livre/zz_olho_vivo_parquet_gabinete/collect_programa/` |
| GTFS | diária, 05:05 | download do GTFS da SPTrans | `coleta_gtfs/` | `/home/livre/zz_olho_vivo_parquet_gabinete/collect_gtfs/` |

Os quatro coletores ficam ativos indefinidamente: os de GPS em laço contínuo, os
diários esperando o próximo horário. A forma de uso é a mesma para todos:

```bash
nohup Rscript <script>.R >> <log>.log 2>&1 &
```

Cada pasta tem um README com opções e detalhes.

### GPS dos ônibus — a cada 30 segundos

`coleta_gps_olho_vivo/R/coletor_de_posicoes_v3.R` consulta `/Posicao`, que devolve
todos os veículos em operação numa única requisição. Cada consulta vira um arquivo
`AAAAMM/AAAAMMDD_HHMMSS.parquet` (uma subpasta por mês), com uma linha por veículo. As colunas são:

- `c`: letreiro da linha;
- `cl`: código da linha × sentido;
- `sl`: sentido (1 ou 2);
- `p`: prefixo do veículo;
- `ta`: horário da posição, em UTC;
- `py`/`px`: latitude/longitude.

Precisa de um token da API Olho Vivo.

### GPS das garagens — a cada 5 minutos

`coleta_gps_olho_vivo/R/coletor_de_posicoes_garagem_v1.R` consulta
`/Posicao/Garagem` empresa por empresa (a API exige o código da empresa). A cada
ciclo, junta todas num único `AAAAMMDD_HHMMSS.parquet`, com as mesmas colunas da
coleta em circulação mais `cod_empresa`. Ciclos sem nenhum veículo em garagem não
geram arquivo. Usa o mesmo token.

### Programação — todo dia

`coleta_horarios_programados/coletar_linhas_sptrans.R` consulta a mesma API que
alimenta a página de itinerários da SPTrans, com uma requisição por linha. Ela traz
a programação de dia útil, sábado e domingo nos dois sentidos. A cada dia, o
coletor grava:

- as respostas originais em `bruto/AAAA-MM-DD/` (JSON compactado);
- seis tabelas Parquet particionadas por `data_coleta=`: `linhas`, `partidas`
  (horário de cada saída programada), `itinerarios`, `eventos`, `tempos` (tempo
  estimado de viagem por período) e `horarios_operacao`.

Não precisa de credenciais. `relatorio_cobertura.R` compara uma coleta com o GTFS.

### GTFS — todo dia

`coleta_gtfs/coletar_gtfs_sptrans.R` verifica diariamente o GTFS publicado pela
SPTrans (link de download direto, sem login). O zip só é gravado
(`gtfs_sptrans_AAAA-MM-DD.zip`) quando o GTFS é novo ou mudou. A verificação
compara o fim do arquivo online com o último zip guardado, sem baixá-lo inteiro.
Toda verificação, com ou sem mudança, vira uma linha em `_indice_coletas.csv`, que
indica qual zip estava vigente em cada dia.

## Estrutura

```
coleta_gps_olho_vivo/          coletores de GPS (circulação e garagens)
  R/coletor_de_posicoes_v3.R
  R/coletor_de_posicoes_garagem_v1.R
  R/old/                       versões antigas, não usadas
coleta_horarios_programados/   coleta diária da programação das linhas
  coletar_linhas_sptrans.R
  relatorio_cobertura.R        compara a coleta com o GTFS
coleta_gtfs/                   coleta diária do GTFS
  coletar_gtfs_sptrans.R
projeto_onibus/                pipeline de reconstrução de viagens e auditoria
  run_pipeline.R               execução completa
  R/                           etapas do pipeline (00_config.R = caminhos e parâmetros)
  src/mapmatch.cpp             map-matching em C++ (Rcpp)
  dados/processados/           saídas (Parquet particionado mes=/linha= + CSVs)
  relatorios/                  relatório geral (Quarto) e relatórios por linha
  app_auditoria/               app Shiny de auditoria
x_dados/                       dados de entrada do pipeline — NÃO versionado
```

## Requisitos

- R ≥ 4.3 e um compilador C++ (para o Rcpp).
- Pacotes R:

  ```r
  install.packages(c(
    "data.table", "arrow", "sf", "lubridate", "ggplot2", "dplyr", "Rcpp",  # pipeline
    "shiny", "bslib", "leaflet", "reactable", "htmltools",                 # app
    "knitr", "svglite",                                                    # relatórios
    "httr2", "jsonlite",                                                   # programação e GTFS
    "tidyverse", "httr", "glue"                                            # coletores de GPS
  ))
  ```

- [Quarto](https://quarto.org) para renderizar os relatórios.

## Pipeline de auditoria

Projeto em desenvolvimento, validado com **duas linhas de teste (`701A-10` e
`7267-10`) em setembro de 2026**. Os resultados dessas duas linhas estão no
repositório (`projeto_onibus/dados/processados/`). Por isso, o app e os relatórios
abrem sem rodar o pipeline. Detalhes em `projeto_onibus/README.md`.

### Abrir o app de auditoria (Shiny)

```bash
cd projeto_onibus
Rscript app_auditoria/rodar.R              # abre em http://127.0.0.1:8766
Rscript app_auditoria/rodar.R --porta 9000 # outra porta
```

No RStudio, também dá para abrir `projeto_onibus/app_auditoria/rodar.R` e executar
com *Source* (o diretório de trabalho deve ser `projeto_onibus`).

No app, escolha a linha e um ou mais dias e marque horários na grade. Ele mostra:

- o mapa com itinerário, paradas e ônibus no instante escolhido;
- o diagrama espaço-tempo;
- a classificação de cada saída programada;
- a linha do tempo dos veículos;
- os registros GPS brutos.

### Gerar os relatórios

```bash
cd projeto_onibus
Rscript relatorios/gerar_relatorios_linhas.R            # um HTML por linha × mês
Rscript relatorios/gerar_relatorios_linhas.R 2026-09 701A-10
quarto render relatorios/relatorio.qmd                  # relatório geral
```

Saídas em `relatorios/linhas/<mes>/<linha>.html` (arquivos únicos, abrem offline).

### Rodar o pipeline

Os dados de entrada não estão no repositório. Os caminhos ficam em
`projeto_onibus/R/00_config.R`. Por padrão, apontam para `x_dados/` na raiz do
repositório; para usar outra pasta, defina `OLHOVIVO_DADOS_DIR`. Entradas:

- posições GPS (Parquet), filtradas por linha;
- GTFS descompactado (`gtfs/AAAAMMDD/`);
- coletas da programação (`cfg$entrada$coletas_api_dir`). Por padrão é a saída do
  coletor (`collect_programa`); outra pasta pode ser definida em `OLHOVIVO_PROGRAMA_DIR`.

```bash
cd projeto_onibus
Rscript run_pipeline.R
```

## Licença

Ver [LICENSE](LICENSE).
