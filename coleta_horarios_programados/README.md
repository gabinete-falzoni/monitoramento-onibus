# Coleta da programação das linhas — SPTrans

Coleta, uma vez por dia, a programação de todas as linhas publicada em
<https://www.sptrans.com.br/itinerarios/linha/>: partidas programadas,
itinerários, eventos na via, tempos estimados de viagem e horário de operação.
Os dados cobrem dia útil, sábado e domingo nos dois sentidos.

Os dados ficam em `/home/livre/zz_olho_vivo_parquet_gabinete/collect_programa`
(altere com `--saida`).

## Executar

```bash
cd coleta_horarios_programados
Rscript coletar_linhas_sptrans.R            # fica ativo e coleta todo dia às 05:00 (SP)
Rscript coletar_linhas_sptrans.R --uma-vez  # coleta agora e sai (~1 min)
Rscript relatorio_cobertura.R               # relatório comparando a coleta com o GTFS
```

Pacotes: `httr2` (>= 1.1), `jsonlite`, `data.table`, `arrow`. Não precisa de
credenciais.

Para deixar rodando em segundo plano:

```bash
nohup Rscript coletar_linhas_sptrans.R >> coleta_programa.log 2>&1 &
```

No modo agendado (sem `--uma-vez`), o horário vem do próprio script (`--hora`,
padrão `05:00`, fuso `America/Sao_Paulo`). Se o script for iniciado depois
desse horário e a coleta do dia ainda não existir, ele coleta na hora e depois
espera o dia seguinte.

| opção | padrão | uso |
|---|---|---|
| `--saida DIR` | `/home/livre/zz_olho_vivo_parquet_gabinete/collect_programa` | onde gravar |
| `--hora HH:MM` | `05:00` | horário diário da coleta (São Paulo) |
| `--uma-vez` | — | coleta imediatamente e encerra |
| `--conexoes N` | `6` | requisições simultâneas à API |
| `--intervalo SEG` | `0.1` | pausa mínima entre lotes de 30 requisições |
| `--linhas A,B` | todas | só algumas linhas (ex.: `--linhas 701A-10,7267-10`) |
| `--refazer` | — | baixa de novo mesmo o que já foi baixado no dia |
| `--data AAAA-MM-DD` | hoje | rótulo da coleta (implica `--uma-vez`; útil para reprocessar JSON de outro dia) |

Se uma coleta for interrompida, rodar de novo no mesmo dia retoma de onde parou:
as linhas já baixadas são puladas. Com 20 falhas seguidas o download para. No
modo agendado, o script tenta de novo até 4 vezes, a cada 30 min.

## Como funciona

A página de cada linha busca os dados, em JSON, numa API pública
(`itinerariosapi.sptrans.com.br`). O script consulta essa mesma API diretamente,
sem navegador:

- 1 requisição para o catálogo de linhas (`RetornarLinhasTeste`);
- 1 requisição por linha (`BuscarDetalheLinhaTeste`). Cada uma traz partidas,
  itinerários, eventos e tempos de **todos** os dias e sentidos.

São ~1.365 requisições pequenas (~50 KB cada), 6 simultâneas, ~15 s no total.
O tipo de dia vem como campo do JSON (`tipoDia` 0/1/2 = U/S/D), então o
resultado não depende do dia da semana em que a coleta roda.

## Armazenamento

```
collect_programa/
  bruto/AAAA-MM-DD/<linha>.json.gz       resposta original da API (auditoria/reprocessamento)
  bruto/AAAA-MM-DD/_catalogo.json.gz
  bruto/AAAA-MM-DD/_log_HHMMSS.csv        status de cada requisição
  linhas/data_coleta=AAAA-MM-DD/part-0.parquet
  partidas/data_coleta=AAAA-MM-DD/part-0.parquet
  itinerarios/data_coleta=.../part-0.parquet
  eventos/...            tempos/...            horarios_operacao/...
```

Há uma tabela por tipo de informação e um arquivo por coleta, com todas as
linhas juntas. Cada coleta acrescenta uma partição `data_coleta=`. O histórico
fica preservado e pode ser lido de uma vez:

```r
library(arrow); library(dplyr)
partidas <- open_dataset("collect_programa/partidas") |>
  filter(codigo == "701A-10", data_coleta == "2026-11-04") |> collect()
```

### Tabelas

| tabela | chave | colunas principais |
|---|---|---|
| `linhas` | codigo | nome, área, consórcio, empresa, letreiros, `circular`, `opera_U/S/D`, `n_partidas_U/S/D`, `exibida_em`, `erro_api` |
| `partidas` | codigo, sentido, tipo_dia, ordem | `hora` (HH:MM), `faixa_horaria`, `veiculo_acessivel` |
| `itinerarios` | codigo, sentido, tipo_dia, ordem | `via`, `numeral`, `n_eventos` |
| `eventos` | codigo, sentido, tipo_dia, ordem | evento, descrição, tipo, periodicidade, dia da semana, horários, desvio |
| `tempos` | codigo, sentido, tipo_dia, periodo | `minutos` (manhã, entrepico, tarde) |
| `horarios_operacao` | codigo, tipo_dia | primeira–última partida em cada terminal |

Convenções:

- `sentido`: 0 = ida (parte do terminal principal; `letreiro_ida` é o
  destino), 1 = volta.
- `tipo_dia`: U/S/D.
- `ordem` segue a ordem da página; partidas após a meia-noite ("00:xx") vêm no fim.
- Em linhas circulares a página mostra um só sentido; `circular = TRUE` segue a
  mesma regra da página.

Linhas `XXXX-1` (e `8700-24`) são atendimentos auxiliares que a página exibe
fundidos à linha principal (ex.: `8000-1` dentro de `8000-10`). Aqui cada uma
tem as próprias partidas; `exibida_em` indica a principal. Para reproduzir o que
o site mostra, una as partidas das duas.

Metrô e CPTM aparecem no catálogo (`METRÔ L1-0` etc.; no GTFS `METRÔ L1`), mas o
site não publica horários para eles.

## Relatório de cobertura

`relatorio_cobertura.R` compara uma coleta (padrão: a mais recente) com um GTFS
descompactado (padrão: o mais recente em `x_dados/gtfs/`). Mostra:

- quais rotas do GTFS foram coletadas;
- quais o site lista sem publicar partidas;
- dias de operação e número de partidas em dia útil, GTFS × site.

Grava `relatorio_cobertura_<data>.md` nesta pasta.

```bash
Rscript relatorio_cobertura.R [--data AAAA-MM-DD] [--gtfs PASTA] [--saida DIR_DA_COLETA]
```
