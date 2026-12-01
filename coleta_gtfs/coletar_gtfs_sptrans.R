#!/usr/bin/env Rscript
################################################################################
# coletar_gtfs_sptrans.R — GTFS da SPTrans
#
# O arquivo é o mesmo oferecido em
#   https://www.sptrans.com.br/desenvolvedores/perfil-desenvolvedor/
# mas o link de download direto não exige login:
#   https://www.sptrans.com.br/umbraco/Surface/PerfilDesenvolvedor/BaixarGTFS?memberName=_sptrans
#
# Agendamento: rodando sem opções, o script fica ativo e coleta todo dia às
# 05:05 (horário de São Paulo). Se for iniciado depois desse horário e a coleta
# do dia ainda não existir, coleta na hora e depois espera o dia seguinte.
#
# Uso:   Rscript coletar_gtfs_sptrans.R                 # agendado, 05:05 diário
#        Rscript coletar_gtfs_sptrans.R --uma-vez       # coleta agora e sai
#        opções: [--saida DIR] [--hora HH:MM] [--refazer]
#
# Só guarda o zip quando o GTFS online é novo ou mudou. Se for igual ao último
# guardado (comparação pelo tamanho e pelo trecho final do zip, sem baixar o
# arquivo todo), apenas acrescenta uma linha em _indice_coletas.csv.
# Ver README.md para detalhes.
################################################################################

suppressPackageStartupMessages({
  library(httr2)
  library(data.table)
})

# ------------------------------------------------------------------------------
# Configuração (pode ser sobrescrita pela linha de comando)
# ------------------------------------------------------------------------------
args_cli <- commandArgs(trailingOnly = TRUE)
arg <- function(nome, padrao = NULL) {
  i <- match(paste0("--", nome), args_cli)
  if (is.na(i)) return(padrao)
  if (i == length(args_cli) || startsWith(args_cli[i + 1], "--")) return(TRUE)
  args_cli[i + 1]
}

TZ_SP <- "America/Sao_Paulo"
hoje_sp <- function() format(Sys.time(), "%Y-%m-%d", tz = TZ_SP)

cfg <- list(
  url        = "https://www.sptrans.com.br/umbraco/Surface/PerfilDesenvolvedor/BaixarGTFS?memberName=_sptrans",
  saida      = arg("saida", "/home/livre/zz_olho_vivo_parquet_gabinete/collect_gtfs"),
  hora       = arg("hora", "05:05"),                 # horário diário da coleta (SP)
  refazer    = isTRUE(arg("refazer", FALSE)),        # refaz a coleta do dia mesmo se já registrada
  uma_vez    = isTRUE(arg("uma-vez", FALSE)),
  max_tentativas_dia    = 4L,                        # novas tentativas se o download falhar
  espera_nova_tentativa = 30 * 60                    # segundos entre tentativas no mesmo dia
)

# arquivos que todo GTFS da SPTrans traz; sem eles o download é considerado inválido
ARQS_OBRIGATORIOS <- c("agency.txt", "routes.txt", "trips.txt", "stops.txt", "stop_times.txt")

ua <- "coleta-gtfs/1.0 (pesquisa; R httr2)"

msg <- function(...) cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = TZ_SP), sprintf(...), "\n")

arq_zip    <- function(data_coleta) file.path(cfg$saida, sprintf("gtfs_sptrans_%s.zip", data_coleta))
arq_indice <- function() file.path(cfg$saida, "_indice_coletas.csv")
BYTES_FINAL <- 65536L   # trecho final do zip comparado (contém o diretório central)

ler_indice <- function() {
  if (!file.exists(arq_indice())) return(data.table())
  idx <- fread(arq_indice(), colClasses = "character")
  # índice da versão anterior do script (coluna igual_anterior, sem "novo")
  if (!"novo" %in% names(idx)) idx[, novo := "TRUE"]
  if ("igual_anterior" %in% names(idx)) idx[, igual_anterior := NULL]
  idx
}

registrar <- function(reg) {
  idx <- ler_indice()
  if (nrow(idx)) idx <- idx[data_coleta != reg$data_coleta]
  cols <- c("data_coleta", "novo", "arquivo", "bytes", "md5", "gtfs_gerado_em", "last_modified", "momento_coleta")
  fwrite(rbind(idx, reg, fill = TRUE)[order(data_coleta), ..cols], arq_indice())
}

# Último zip guardado (registro do índice), ou NULL se não houver
ultimo_guardado <- function(antes_de) {
  idx <- ler_indice()
  if (!nrow(idx)) return(NULL)
  idx <- idx[novo == "TRUE" & data_coleta < antes_de & file.exists(file.path(cfg$saida, arquivo))]
  if (!nrow(idx)) return(NULL)
  idx[order(data_coleta)][.N]
}

req_gtfs <- function() {
  request(cfg$url) |>
    req_user_agent(ua) |>
    req_retry(max_tries = 5, backoff = function(i) min(120, 2^i * 5),
              is_transient = function(r) resp_status(r) %in% c(429, 500, 502, 503, 504))
}

# Compara o arquivo online com um zip local sem baixá-lo inteiro: pede só o
# trecho final (HTTP Range). O fim de um zip é o diretório central, com nome,
# CRC32, tamanho e data de cada arquivo interno; tamanho total + trecho final
# iguais => mesmo GTFS. Devolve TRUE/FALSE, ou NA se não deu para comparar.
igual_ao_local <- function(zip_local) {
  resp <- tryCatch(req_gtfs() |> req_timeout(120) |>
                     req_headers(Range = sprintf("bytes=-%d", BYTES_FINAL)) |> req_perform(),
                   error = function(e) { msg("Requisição parcial falhou: %s", conditionMessage(e)); NULL })
  if (is.null(resp) || resp_status(resp) != 206) return(NA)
  total <- suppressWarnings(as.numeric(sub(".*/", "", resp_header(resp, "content-range", ""))))
  if (is.na(total)) return(NA)
  if (total != file.size(zip_local)) return(FALSE)
  n <- min(BYTES_FINAL, total)
  con <- file(zip_local, "rb"); on.exit(close(con))
  seek(con, total - n)
  identical(readBin(con, "raw", n), resp_body_raw(resp))
}

# ------------------------------------------------------------------------------
# Uma coleta: verifica se mudou; se sim, baixa, valida e guarda. Sempre registra
# uma linha no índice.
# ------------------------------------------------------------------------------
coletar <- function(data_coleta) {
  dir.create(cfg$saida, recursive = TRUE, showWarnings = FALSE)
  if (coleta_existe(data_coleta) && !cfg$refazer) {
    msg("Coleta %s já registrada no índice — nada a fazer.", data_coleta)
    return(TRUE)
  }
  msg("=== Coleta %s | saída: %s ===", data_coleta, cfg$saida)
  agora <- function() format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = TZ_SP)

  ref <- ultimo_guardado(data_coleta)
  if (!is.null(ref)) {
    igual <- igual_ao_local(file.path(cfg$saida, ref$arquivo))
    if (isTRUE(igual)) {
      registrar(data.table(data_coleta = data_coleta, novo = "FALSE", arquivo = ref$arquivo,
                           bytes = ref$bytes, md5 = ref$md5, gtfs_gerado_em = ref$gtfs_gerado_em,
                           last_modified = NA_character_, momento_coleta = agora()))
      msg("GTFS online igual a %s (gerado em %s) — não baixado, só registrado.", ref$arquivo, ref$gtfs_gerado_em)
      return(TRUE)
    }
    if (is.na(igual)) msg("Não foi possível comparar pelo trecho final — baixando para comparar pelo md5.")
  }

  destino <- arq_zip(data_coleta)
  tmp <- paste0(destino, ".tmp")
  on.exit(unlink(tmp), add = TRUE)
  resp <- req_gtfs() |> req_timeout(600) |> req_perform(path = tmp)

  # Validação: precisa ser um zip com os arquivos GTFS básicos
  conteudo <- tryCatch(utils::unzip(tmp, list = TRUE), error = function(e) NULL)
  if (is.null(conteudo) || !all(ARQS_OBRIGATORIOS %in% conteudo$Name)) {
    stop(sprintf("resposta não é um GTFS válido (%s, %s bytes)",
                 resp_header(resp, "content-type", "?"), file.size(tmp)))
  }
  md5 <- unname(tools::md5sum(tmp))
  reg <- data.table(data_coleta = data_coleta, novo = "TRUE", arquivo = basename(destino),
                    bytes = as.character(file.size(tmp)), md5 = md5,
                    gtfs_gerado_em = format(max(conteudo$Date), "%Y-%m-%d %H:%M"),  # data dos arquivos no zip
                    last_modified = resp_header(resp, "last-modified", NA_character_),
                    momento_coleta = agora())

  # Rede de segurança: conteúdo idêntico a algum zip já guardado => descarta
  idx <- ler_indice()
  md5_novo <- md5; dia <- data_coleta   # nomes distintos das colunas do índice
  ja <- if (nrow(idx)) idx[novo == "TRUE" & md5 == md5_novo & data_coleta != dia &
                             file.exists(file.path(cfg$saida, arquivo))] else data.table()
  if (nrow(ja)) {
    reg[, `:=`(novo = "FALSE", arquivo = ja$arquivo[1])]
    registrar(reg)
    msg("GTFS baixado é idêntico a %s (md5) — descartado, só registrado.", ja$arquivo[1])
    return(TRUE)
  }

  file.rename(tmp, destino)   # escrita atômica: arquivo parcial nunca vira "pronto"
  registrar(reg)
  msg("GTFS NOVO gravado: %s — %.1f MB, %d arquivos, gerado em %s.", basename(destino),
      file.size(destino) / 2^20, nrow(conteudo), reg$gtfs_gerado_em)
  TRUE
}

coleta_existe <- function(data_coleta) {
  idx <- ler_indice()
  nrow(idx) > 0 && data_coleta %in% idx$data_coleta
}

coletar_com_tentativas <- function(data_coleta) {
  for (t in seq_len(cfg$max_tentativas_dia)) {
    ok <- tryCatch(coletar(data_coleta), error = function(e) {
      msg("ERRO na coleta %s: %s", data_coleta, conditionMessage(e)); FALSE
    })
    if (isTRUE(ok)) return(invisible(TRUE))
    if (t < cfg$max_tentativas_dia) {
      msg("Nova tentativa (%d/%d) em %d min.", t + 1, cfg$max_tentativas_dia, cfg$espera_nova_tentativa / 60)
      Sys.sleep(cfg$espera_nova_tentativa)
    }
  }
  msg("Coleta %s falhou após %d tentativas.", data_coleta, cfg$max_tentativas_dia)
  invisible(FALSE)
}

# Próximo horário de coleta (POSIXct em SP) a partir de agora
proxima_execucao <- function() {
  alvo <- as.POSIXct(paste(hoje_sp(), cfg$hora), format = "%Y-%m-%d %H:%M", tz = TZ_SP)
  if (alvo <= Sys.time())
    alvo <- as.POSIXct(paste(format(as.Date(hoje_sp()) + 1), cfg$hora), format = "%Y-%m-%d %H:%M", tz = TZ_SP)
  alvo
}

# Dorme em blocos curtos para não se perder com suspensão da máquina/ajuste de relógio
dormir_ate <- function(quando) {
  repeat {
    falta <- as.numeric(difftime(quando, Sys.time(), units = "secs"))
    if (falta <= 0) break
    Sys.sleep(min(falta, 300))
  }
}

# ------------------------------------------------------------------------------
# Execução
# ------------------------------------------------------------------------------
if (cfg$uma_vez) {
  coletar_com_tentativas(hoje_sp())
} else {
  msg("Agendado: coleta diária às %s (%s). Saída: %s", cfg$hora, TZ_SP, cfg$saida)
  hora_hoje <- as.POSIXct(paste(hoje_sp(), cfg$hora), format = "%Y-%m-%d %H:%M", tz = TZ_SP)
  if (Sys.time() >= hora_hoje && !coleta_existe(hoje_sp())) {
    msg("Coleta de hoje ainda não existe — coletando agora.")
    coletar_com_tentativas(hoje_sp())
  }
  repeat {
    prox <- proxima_execucao()
    msg("Próxima coleta: %s", format(prox, "%Y-%m-%d %H:%M %Z", tz = TZ_SP))
    dormir_ate(prox)
    coletar_com_tentativas(hoje_sp())
    gc()
  }
}
