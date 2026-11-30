suppressPackageStartupMessages(library(tidyverse))
suppressPackageStartupMessages(library(httr))
suppressPackageStartupMessages(library(jsonlite))
suppressPackageStartupMessages(library(arrow))
suppressPackageStartupMessages(library(glue))
# library(sendmailR)

# Coletor de posições dos veículos NAS GARAGENS (/Posicao/Garagem).
#
# Versão do coletor_de_posicoes_v3.R para rodar em paralelo a ele (outra
# instância / outro terminal). A API não tem uma query única para todas as
# garagens: /Posicao/Garagem exige codigoEmpresa (sem ele → 404; com 0 →
# lista vazia). Por isso, a cada ciclo, consulta-se uma vez cada empresa
# listada em /Empresa e junta-se tudo num único .parquet por snapshot.
#
# Mantido em script separado para não comprometer o intervalo de 30 s do
# coletor principal: são ~27 requisições por ciclo e, em caso de lentidão da
# API, cada uma pode levar até o timeout. Como a posição na garagem não exige
# a mesma granularidade, o padrão aqui é coletar, esperar 5 min e repetir.

# =========================
# Configuration
# =========================

# Caminhos configuráveis por variáveis de ambiente. Padrão: pasta x_dados/ na
# raiz do repositório (fora do git).
#   OLHOVIVO_DADOS_DIR       pasta de dados          (padrão: <repo>/x_dados)
#   OLHOVIVO_TOKEN           token da API Olho Vivo  (ou, se vazio, lido de
#   OLHOVIVO_TOKEN_FILE      arquivo com o token     <dados>/token_olho_vivo.txt)
#   OLHOVIVO_SAIDA_GARAGEM   onde gravar os .parquet
#                            (padrão: /home/livre/zz_olho_vivo_parquet_gabinete/collect_garagem)
#   OLHOVIVO_INTERVALO_GARAGEM  segundos de espera entre coletas (padrão: 300)
dir_script <- local({
  f <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  if (length(f)) dirname(normalizePath(f[1])) else getwd()
})
pasta_base <- Sys.getenv("OLHOVIVO_DADOS_DIR",
                         normalizePath(file.path(dir_script, "..", "..", "x_dados"), mustWork = FALSE))
pasta_out  <- Sys.getenv("OLHOVIVO_SAIDA_GARAGEM",
                         "/home/livre/zz_olho_vivo_parquet_gabinete/collect_garagem")
dir.create(pasta_out, recursive = TRUE, showWarnings = FALSE)

token <- Sys.getenv("OLHOVIVO_TOKEN")
if (!nzchar(token)) {
  token_path <- Sys.getenv("OLHOVIVO_TOKEN_FILE", file.path(pasta_base, "token_olho_vivo.txt"))
  if (!file.exists(token_path))
    stop("Token da API Olho Vivo não encontrado: defina OLHOVIVO_TOKEN ou crie ", token_path)
  token <- trimws(readLines(token_path, warn = FALSE))
}

base_url    <- "https://api.olhovivo.sptrans.com.br/v2.1"

poll_interval    <- as.numeric(Sys.getenv("OLHOVIVO_INTERVALO_GARAGEM", "300"))  # seconds
retry_pause      <- 10   # seconds
max_failures     <- 30   # retryable errors only
auth_max_retries <- 10   # auth retries
empresas_ttl     <- 6 * 3600  # recarrega a lista de empresas a cada 6 h

handle <- handle(base_url)

# =========================
# Email Alert (with cooldown)
# =========================

last_auth_alert <- NULL
auth_alert_cooldown <- 300  # seconds

should_send_auth_alert <- function() {
  now <- Sys.time()

  if (is.null(last_auth_alert) ||
      difftime(now, last_auth_alert, units = "secs") > auth_alert_cooldown) {

    last_auth_alert <<- now
    return(TRUE)
  }

  FALSE
}

# send_alert_email <- function(msg) {
#
#   from <- "monitor@yourdomain.com"
#   to   <- "you@yourdomain.com"
#
#   subject <- "🚨 Olho Vivo Collector (garagem) - AUTH ERROR"
#
#   body <- paste(
#     "Authentication failure detected:\n\n",
#     msg,
#     "\n\nTime:", Sys.time()
#   )
#
#   tryCatch({
#     sendmail(
#       from = from,
#       to = to,
#       subject = subject,
#       msg = body,
#       control = list(smtpServer = "your.smtp.server")
#     )
#   }, error = function(e) {
#     message("Failed to send alert email: ", e$message)
#   })
# }

# =========================
# Connectivity Check
# =========================

has_internet <- function() {
  tryCatch({
    GET("https://www.google.com", timeout(3))
    TRUE
  }, error = function(e) FALSE)
}

# =========================
# Custom error helpers
# =========================

auth_error <- function(msg) {
  structure(list(message = msg), class = c("auth_error", "error", "condition"))
}

retryable_error <- function(msg) {
  structure(list(message = msg), class = c("retryable_error", "error", "condition"))
}

# =========================
# Authentication
# =========================

authenticate <- function() {

  message("Authenticating...")

  res <- tryCatch({
    POST(
      url    = paste0(base_url, "/Login/Autenticar?token=", token),
      encode = "form",
      handle = handle,
      timeout(10)
    )
  }, error = function(e) {
    stop(retryable_error(paste("Auth request failed:", e$message)))
  })

  if (status_code(res) >= 500) {
    stop(retryable_error(paste("Auth server error:", status_code(res))))
  }

  if (status_code(res) == 401) {
    stop(auth_error("Authentication unauthorized (401) - invalid token"))
  }

  stop_for_status(res)

  ok <- content(res, "text", encoding = "UTF-8")

  if (ok != "true") {
    stop(auth_error("Authentication returned FALSE - invalid token"))
  }

  invisible(TRUE)
}

# =========================
# Safe GET wrapper
# =========================

safe_get_json <- function(endpoint) {

  res <- tryCatch({
    GET(
      url    = paste0(base_url, endpoint),
      handle = handle,
      timeout(10)
    )
  }, error = function(e) {
    stop(retryable_error(paste("GET failed:", e$message)))
  })

  # Session expired → try re-auth
  if (status_code(res) == 401) {
    message("Session expired. Re-authenticating...")

    tryCatch({
      authenticate()
    }, error = function(e) {
      stop(auth_error("Re-authentication failed"))
    })

    res <- tryCatch({
      GET(
        url    = paste0(base_url, endpoint),
        handle = handle,
        timeout(10)
      )
    }, error = function(e) {
      stop(retryable_error(paste("GET failed after re-auth:", e$message)))
    })
  }

  if (status_code(res) >= 500) {
    stop(retryable_error(paste("Server error:", status_code(res))))
  }

  stop_for_status(res)

  fromJSON(content(res, "text", encoding = "UTF-8"), flatten = TRUE)
}

# =========================
# Empresas (com cache)
# =========================

# A lista de empresas muda raramente; é consultada no início e recarregada a
# cada `empresas_ttl`. Se a recarga falhar, segue-se com a última lista boa.
empresas_cache    <- NULL
empresas_cache_ts <- NULL

get_empresas <- function() {

  fresh <- !is.null(empresas_cache) &&
    difftime(Sys.time(), empresas_cache_ts, units = "secs") < empresas_ttl

  if (fresh) return(empresas_cache)

  emp <- tryCatch({

    json <- safe_get_json("/Empresa")

    # /Empresa → e[] (áreas) → e[] (empresas: a, c, n). Uma mesma empresa
    # pode aparecer em mais de uma área; a posição na garagem é por empresa.
    bind_rows(json$e$e) %>%
      transmute(cod_empresa = as.integer(c), nome_empresa = n) %>%
      distinct(cod_empresa, .keep_all = TRUE)

  }, auth_error = function(e) {
    stop(e)
  }, error = function(e) {
    if (is.null(empresas_cache)) stop(e)
    message("Falha ao atualizar lista de empresas (", conditionMessage(e),
            "); usando a lista anterior.")
    NULL
  })

  if (!is.null(emp) && nrow(emp) > 0) {
    if (is.null(empresas_cache) || !identical(emp$cod_empresa, empresas_cache$cod_empresa)) {
      message("Lista de empresas carregada: ", nrow(emp), " empresas.")
    }
    empresas_cache    <<- emp
    empresas_cache_ts <<- Sys.time()
  } else if (is.null(empresas_cache)) {
    stop(retryable_error("Lista de empresas vazia"))
  }

  empresas_cache
}

# =========================
# Data collection
# =========================

get_garage_positions_empresa <- function(cod_empresa) {

  json <- safe_get_json(glue("/Posicao/Garagem?codigoEmpresa={cod_empresa}"))

  if (is.null(json$l) || NROW(json$l) == 0) return(NULL)

  json$l %>%
    unnest(vs) %>%
    select(-any_of(c("lt0","lt1","qv","a","sv","is"))) %>%
    mutate(cod_empresa = as.integer(cod_empresa))
}

ultimas_falhas <- ""

get_garage_positions <- function() {

  empresas <- get_empresas()

  falhas <- character(0)

  dfs <- map(empresas$cod_empresa, function(cod) {
    tryCatch(
      get_garage_positions_empresa(cod),
      # Erro de autenticação interrompe o ciclo inteiro (tratado no loop).
      auth_error = function(e) stop(e),
      # Demais erros: perde-se só essa empresa neste snapshot.
      error = function(e) {
        falhas <<- c(falhas, glue("{cod} ({conditionMessage(e)})"))
        NULL
      }
    )
  })

  if (length(falhas) == nrow(empresas)) {
    stop(retryable_error(paste("Todas as empresas falharam. Ex.:", falhas[1])))
  }

  # Algumas empresas (ex.: 600/602/603, "Oper.Assist.SPTRANS") respondem 500
  # de forma permanente. Para não poluir o log a cada ciclo, só avisa quando o
  # conjunto de empresas com falha muda.
  falhas_txt <- paste(sort(falhas), collapse = "; ")
  if (!identical(falhas_txt, ultimas_falhas)) {
    if (length(falhas) > 0) {
      message(format(Sys.time(), "%H:%M:%S"), " - ", length(falhas), "/", nrow(empresas),
              " empresas falhando (aviso repetido só se mudar): ", falhas_txt)
    } else if (nzchar(ultimas_falhas)) {
      message(format(Sys.time(), "%H:%M:%S"), " - todas as empresas voltaram a responder.")
    }
    ultimas_falhas <<- falhas_txt
  }

  bind_rows(dfs)
}

# =========================
# File writer
# =========================

write_snapshot <- function(df) {
  filename <- glue("{format(Sys.time(), '%Y%m%d_%H%M%S')}.parquet")
  write_parquet(df, file.path(pasta_out, filename))
}

# =========================
# Main loop
# =========================

run_collector <- function() {

  authenticate()

  failures <- 0

  repeat {

    tryCatch({

      # message("Collecting at ", Sys.time())

      df <- get_garage_positions()

      if (nrow(df) > 0) {
        write_snapshot(df)
      } else {
        message(format(Sys.time(), "%H:%M:%S"), " - nenhum veículo em garagem; snapshot não gravado.")
      }

      failures <- 0
      Sys.sleep(poll_interval)

    },

    retryable_error = function(e) {

      failures <<- failures + 1

      message("Retryable error: ", e$message)
      message("Failure #", failures)

      if (!has_internet()) {
        message("No internet connection detected.")
      }

      if (failures >= max_failures) {
        stop("Max retryable failures reached. Aborting.")
      }

      message("Retrying in ", retry_pause, " seconds...")
      Sys.sleep(retry_pause)
    },

    auth_error = function(e) {

      message("AUTH ERROR: ", e$message)

      # if (should_send_auth_alert()) {
      #   send_alert_email(e$message)
      # }

      success <- FALSE

      for (i in seq_len(auth_max_retries)) {

        message("Auth retry attempt ", i, "/", auth_max_retries)

        Sys.sleep(retry_pause)

        success <- tryCatch({
          authenticate()
          TRUE
        }, error = function(err) {
          message("Retry failed: ", err$message)
          FALSE
        })

        if (success) {
          message("Re-authentication succeeded. Resuming operation.")
          break
        }
      }

      if (!success) {
        stop("Authentication failed after retries. Aborting.")
      }
    },

    error = function(e) {

      failures <<- failures + 1

      message("Unknown error: ", e$message)
      message("Failure #", failures)

      if (failures >= max_failures) {
        stop("Max failures reached. Aborting.")
      }

      Sys.sleep(retry_pause)
    })
  }
}

# =========================
# Start
# =========================

# run_collector()

run_with_restart <- function() {

  repeat {

    message("=== Starting garage collector cycle at ", Sys.time(), " ===")
    message("Saída: ", pasta_out)

    # Força recarregar a lista de empresas após um reinício
    empresas_cache    <<- NULL
    empresas_cache_ts <<- NULL
    gc()

    tryCatch({

      run_collector()

    }, error = function(e) {

      message("FATAL ERROR: ", e$message)

      message("Waiting 10 minutes (possible API maintenance)...")
      Sys.sleep(600)

      message("Reinitializing everything...")
    })
  }
}

run_with_restart()
