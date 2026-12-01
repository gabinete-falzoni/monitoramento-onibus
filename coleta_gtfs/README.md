# Coleta do GTFS — SPTrans

Baixa todo dia o GTFS publicado em
<https://www.sptrans.com.br/desenvolvedores/perfil-desenvolvedor/>.

A página exige login, mas o link de download direto não:
`https://www.sptrans.com.br/umbraco/Surface/PerfilDesenvolvedor/BaixarGTFS?memberName=_sptrans`
(testado em 01/12/2026: HTTP 200, zip de ~14 MB com 10 arquivos).

Os dados ficam em `/home/livre/zz_olho_vivo_parquet_gabinete/collect_gtfs`
(altere com `--saida`).

## Executar

```bash
cd coleta_gtfs
Rscript coletar_gtfs_sptrans.R            # fica ativo e coleta todo dia às 05:05 (SP)
Rscript coletar_gtfs_sptrans.R --uma-vez  # coleta agora e sai (~2 s)
```

Pacotes: `httr2`, `data.table`.

Para deixar rodando em segundo plano:

```bash
nohup Rscript coletar_gtfs_sptrans.R >> coleta_gtfs.log 2>&1 &
```

Se o script for iniciado depois das 05:05 e a coleta do dia ainda não estiver
no índice, ele coleta na hora e depois espera o dia seguinte. Se o download
falhar (ou não vier um zip GTFS válido), tenta de novo até 4 vezes, a cada 30 min.

## Só guarda GTFS novo

A SPTrans não atualiza o GTFS todo dia. A cada coleta, o script compara o
arquivo online com o último zip guardado **sem baixá-lo inteiro**. Ele pede só os
últimos 64 KB (requisição HTTP `Range`) e o tamanho total. O fim de um zip é o
diretório central, que lista nome, CRC32, tamanho e data de cada arquivo interno.
Se o tamanho e esse trecho forem iguais, o conteúdo é o mesmo.

- **Igual ao último guardado:** nada é baixado. Só entra uma linha no índice com
  `novo = FALSE`, apontando para o zip já existente.
- **Diferente:** o zip é baixado e validado. Por segurança, o md5 é comparado com
  todos os zips já guardados. Se for idêntico a algum deles (por exemplo, a SPTrans
  voltou a uma versão anterior), o download é descartado e só o índice é
  atualizado. Caso contrário, o arquivo é gravado como `gtfs_sptrans_<data>.zip`
  com `novo = TRUE`.
- Se não der para comparar pelo trecho final (servidor sem suporte a `Range`),
  o script baixa o arquivo e decide pelo md5.

| opção | padrão | uso |
|---|---|---|
| `--saida DIR` | `/home/livre/zz_olho_vivo_parquet_gabinete/collect_gtfs` | onde gravar |
| `--hora HH:MM` | `05:05` | horário diário da coleta (São Paulo) |
| `--uma-vez` | — | coleta imediatamente e encerra |
| `--refazer` | — | refaz a coleta do dia mesmo se já registrada no índice |

## Armazenamento

```
collect_gtfs/
  gtfs_sptrans_AAAA-MM-DD.zip   zip original, como baixado — só nos dias em que o GTFS mudou
  _indice_coletas.csv           uma linha por dia de coleta
```

Colunas de `_indice_coletas.csv`:

| coluna | conteúdo |
|---|---|
| `data_coleta` | dia da coleta |
| `novo` | `TRUE` se o zip foi gravado nesse dia; `FALSE` se o GTFS online era igual a um já guardado |
| `arquivo` | zip que contém o GTFS vigente naquele dia (o próprio, ou o anterior idêntico) |
| `bytes`, `md5` | do zip em `arquivo` |
| `gtfs_gerado_em` | data mais recente dos arquivos dentro do zip |
| `last_modified` | cabeçalho HTTP (só quando houve download) |
| `momento_coleta` | quando a coleta rodou |

Para saber qual GTFS valia num dia qualquer, basta ler a coluna `arquivo` da
linha correspondente.

O download passa pelo cache da Cloudflare (`max-age` de 2 h), então o zip
pode refletir a versão que a SPTrans publicou algumas horas antes.
