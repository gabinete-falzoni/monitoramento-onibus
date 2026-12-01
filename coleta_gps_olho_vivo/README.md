# Coleta das posições GPS — API Olho Vivo

Dois coletores contínuos das posições dos ônibus, pela
[API Olho Vivo](https://www.sptrans.com.br/desenvolvedores/) da SPTrans. Rodam
em paralelo, cada um em seu próprio processo:

| script | endpoint | intervalo | saída padrão |
|---|---|---|---|
| `R/coletor_de_posicoes_v3.R` | `/Posicao` — veículos em circulação | 30 s | `/home/livre/zz_olho_vivo_parquet_gabinete/AAAAMM/` |
| `R/coletor_de_posicoes_garagem_v1.R` | `/Posicao/Garagem` — veículos nas garagens | 5 min | `/home/livre/zz_olho_vivo_parquet_gabinete/collect_garagem/` |

`R/old/` guarda versões antigas, que não são usadas.

## Executar

Os dois precisam de um token da API Olho Vivo:

```bash
export OLHOVIVO_TOKEN="seu_token"    # ou salve em x_dados/token_olho_vivo.txt
```

```bash
cd coleta_gps_olho_vivo/R
nohup Rscript coletor_de_posicoes_v3.R >> coleta_gps.log 2>&1 &
nohup Rscript coletor_de_posicoes_garagem_v1.R >> coleta_garagem.log 2>&1 &
```

Pacotes: `tidyverse`, `httr`, `jsonlite`, `arrow`, `glue`.

Os coletores rodam indefinidamente:

- reautenticam quando a sessão expira;
- toleram até 30 erros seguidos de rede ou servidor, com 10 s entre tentativas;
- depois disso, esperam 10 min (possível manutenção da API) e reiniciam do zero.

### Variáveis de ambiente

| variável | padrão | uso |
|---|---|---|
| `OLHOVIVO_DADOS_DIR` | `<repositório>/x_dados` | pasta de dados (onde fica o token) |
| `OLHOVIVO_TOKEN` | — | token da API |
| `OLHOVIVO_TOKEN_FILE` | `<dados>/token_olho_vivo.txt` | arquivo com o token, se `OLHOVIVO_TOKEN` estiver vazio |
| `OLHOVIVO_SAIDA_GPS` | `/home/livre/zz_olho_vivo_parquet_gabinete` | saída do coletor de circulação (uma subpasta `AAAAMM/` por mês) |
| `OLHOVIVO_SAIDA_GARAGEM` | `/home/livre/zz_olho_vivo_parquet_gabinete/collect_garagem` | saída do coletor de garagens |
| `OLHOVIVO_INTERVALO_GARAGEM` | `300` | segundos entre coletas das garagens |

## O que é gravado

Cada consulta vira um arquivo `AAAAMMDD_HHMMSS.parquet` (hora local da
máquina), com uma linha por veículo. O coletor de circulação grava numa subpasta
por mês (`AAAAMM/`); o de garagens, direto na pasta de saída.

| coluna | conteúdo |
|---|---|
| `c` | letreiro da linha (ex.: `701A-10`) |
| `cl` | código interno da linha na API (um por linha × sentido) |
| `sl` | sentido: 1 = ida (terminal principal → secundário), 2 = volta |
| `p` | prefixo do veículo |
| `ta` | horário da posição, informado pelo veículo (UTC, ISO 8601) |
| `py`, `px` | latitude e longitude |
| `cod_empresa` | só no coletor de garagens: código da empresa operadora |

Os campos da API que não são usados (`lt0`, `lt1`, `qv`, `a`, `sv`, `is`) são
descartados.

**Circulação (`/Posicao`):** uma única requisição traz todos os veículos em
operação (~11 mil numa consulta às 9h de um dia útil). São até ~2.880
arquivos por dia.

**Garagens (`/Posicao/Garagem`):** a API exige o código da empresa. Por isso, a
cada ciclo o coletor consulta cada empresa de `/Empresa` (~27 requisições) e
junta tudo num único arquivo. A lista de empresas é recarregada a cada 6 h.

- Se uma empresa falhar, só ela fica de fora daquele arquivo. Algumas respondem
  com erro 500 de forma permanente; o log só avisa quando o conjunto de empresas
  com falha muda.
- Se não houver nenhum veículo em garagem, o arquivo daquele ciclo não é gravado.
