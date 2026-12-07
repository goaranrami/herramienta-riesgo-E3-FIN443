# =============================================================================
# FIN443 - UAI 2026 - Examen Final (E3) - Parte B: herramienta_E3.R
# Autor: Gonzalo Araneda Ramirez | RUT: 20.298.170-4
# -----------------------------------------------------------------------------
# Uso:  Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>
# Une desafio4.R (riesgo y backtest), desafio5.R (opciones, NSS, bonos) y
# desafio6.R (habilidad vs suerte, GARCH, QLIKE) en una sola herramienta.
# Solo R base puro: sin paquetes externos, sin cambiar el directorio de trabajo
# y sin rutas fijas. La carpeta de datos SOLO se lee; todo se escribe en
# <carpeta_salida>.
# Salidas: resultados_E3.csv (30 metricas) y resumen_memo_E3.csv (apoyo al memo).
# =============================================================================
options(stringsAsFactors = FALSE, warn = 1)
t_ini <- Sys.time()
msg <- function(...) cat(format(Sys.time(), "%H:%M:%S"), "|", ..., "\n")

# ---- 1. Interfaz de comando ---------------------------------------------------
args <- commandArgs(TRUE)
if (length(args) < 3)
  stop("Uso: Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>", call. = FALSE)
carpeta_datos  <- args[1]
rut_arg        <- args[2]
carpeta_salida <- args[3]
dir.create(carpeta_salida, recursive = TRUE, showWarnings = FALSE)
if (identical(normalizePath(carpeta_datos, mustWork = FALSE),
              normalizePath(carpeta_salida, mustWork = FALSE)))
  stop("carpeta_salida debe ser distinta de carpeta_datos (la carpeta de datos no se modifica).",
       call. = FALSE)
ruta     <- function(f) file.path(carpeta_datos, f)     # entradas
ruta_out <- function(f) file.path(carpeta_salida, f)    # salidas

# ---- Funciones auxiliares comunes ----------------------------------------------
norm_rut <- function(x) toupper(gsub("[. ]", "", trimws(as.character(x))))
anum <- function(x) suppressWarnings(as.numeric(gsub(",", ".", trimws(as.character(x)), fixed = TRUE)))

# Lector de archivos chicos: detecta ";" (chileno) o "," y puede ignorar comentarios (#)
leer_auto <- function(path, comentarios = FALSE) {
  lin <- readLines(path, warn = FALSE, encoding = "UTF-8")
  lin <- sub("^\ufeff", "", lin)
  lin <- lin[nzchar(trimws(lin))]
  if (comentarios) lin <- lin[!grepl("^\\s*#", lin)]
  l1 <- lin[1]
  cc <- if (comentarios) "#" else ""
  if (grepl(";", l1, fixed = TRUE))
    d <- read.csv(path, sep = ";", dec = ",", strip.white = TRUE, fileEncoding = "UTF-8-BOM",
                  comment.char = cc)
  else
    d <- read.csv(path, strip.white = TRUE, fileEncoding = "UTF-8-BOM", comment.char = cc)
  names(d) <- tolower(trimws(names(d)))
  d
}

# Texto de fecha -> dias desde 1970. Acepta aaaa-mm-dd, dd/mm/aaaa y dd-mm-aaaa.
fecha_a_num <- function(x) {
  x <- as.character(x)
  u <- unique(x)
  v <- trimws(u)
  out <- rep(NA_real_, length(u))
  iso <- grepl("^[0-9]{4}-[0-9]{1,2}-[0-9]{1,2}", v)
  if (any(iso))  out[iso]  <- as.numeric(as.Date(substr(v[iso], 1, 10), "%Y-%m-%d"))
  if (any(!iso)) out[!iso] <- as.numeric(as.Date(gsub("-", "/", v[!iso], fixed = TRUE), "%d/%m/%Y"))
  malas <- is.na(out) & !is.na(u) & nzchar(v)
  if (any(malas)) warning("Fechas no reconocidas, ej.: ", paste(head(u[malas], 3), collapse = " | "))
  out[match(x, u)]
}

tablas_vigencia <- function(m) {
  rk <- ave(seq_len(nrow(m)), m$ticker, FUN = seq_along)
  lapply(seq_len(max(rk)), function(r) m[rk == r, c("ticker", "idx", "desde_n", "hasta_n")])
}

asignar_id <- function(ticker, day, tablas) {
  id <- rep(NA_integer_, length(ticker))
  for (tab in tablas) {
    j <- match(ticker, tab$ticker)
    w <- which(!is.na(j) & is.na(id))
    if (!length(w)) next
    jj <- j[w]
    bien <- which(day[w] >= tab$desde_n[jj] & day[w] <= tab$hasta_n[jj])
    id[w[bien]] <- tab$idx[jj[bien]]
  }
  id
}

sumar_por_dia <- function(di, x, nd) {
  out <- numeric(nd)
  if (length(di)) { s <- rowsum(x, di); out[as.integer(rownames(s))] <- s[, 1] }
  out
}

agrupar <- function(j, v, producto = FALSE) {
  uj <- unique(j); g <- match(j, uj)
  x <- if (producto) exp(rowsum(log(v), g)) else rowsum(v, g)
  list(fila = uj, val = x[, 1])
}

xlogy <- function(x, y) if (x == 0) 0 else x * log(y)    # 0 * ln 0 = 0

# =============================================================================
# 2. TABLAS CHICAS: maestro, cartera por RUT, salidas de bolsa
# =============================================================================
mae <- leer_auto(ruta("maestro_emisores.csv"))
mae$id     <- trimws(as.character(mae$id))
mae$ticker <- trimws(mae$ticker)
mae$bolsa  <- toupper(trimws(mae$bolsa))
uid <- unique(mae$id); n_uid <- length(uid)
mae$idx     <- match(mae$id, uid)
mae$desde_n <- fecha_a_num(mae$desde)
mae$hasta_n <- fecha_a_num(mae$hasta)

car_all <- leer_auto(ruta("carteras_E3.csv"))
car <- car_all[norm_rut(car_all$rut) == norm_rut(rut_arg), , drop = FALSE]
if (nrow(car) == 0) stop("RUT no encontrado en carteras_E3.csv: ", rut_arg)
car$idx  <- match(trimws(as.character(car$id)), uid)
car$peso <- anum(car$peso)
if (anyNA(car$idx))  stop("Hay ids de la cartera del RUT ", rut_arg, " que no estan en maestro_emisores.csv")
if (anyNA(car$peso)) stop("Hay pesos no numericos en la cartera del RUT ", rut_arg)
s <- rowsum(car$peso, car$idx)
w_id <- numeric(n_uid); w_id[as.integer(rownames(s))] <- s[, 1]
if (abs(sum(w_id) - 1) > 1e-6) warning("Los pesos de la cartera suman ", sum(w_id), " (se esperaba ~1)")
msg("Cartera del RUT", rut_arg, ":", nrow(car), "filas | pesos suman", round(sum(w_id), 8))

sal <- leer_auto(ruta("salidas_de_bolsa.csv"))
sal$idx <- match(trimws(as.character(sal$id)), uid)
sal <- sal[!is.na(sal$idx) & !duplicated(sal$idx), ]
sal$ult_n <- fecha_a_num(sal$ultimo_dia)
sal$ret_f <- anum(sal$retorno_final)
ult_lim <- rep(Inf, n_uid)
oku <- !is.na(sal$ult_n); ult_lim[sal$idx[oku]] <- sal$ult_n[oku]   # ultimo_dia por emisor

# =============================================================================
# 3. LECTOR UNIFICADO (UNA SOLA PASADA POR precios_SCL.csv y precios_NYC.csv)
# =============================================================================
procesar_precios <- function(path, sep, dec, tag, chunk = 2e6) {
  mt <- mae[mae$bolsa == tag, ]
  if (nrow(mt) == 0) mt <- mae                       # por si 'bolsa' usa otros nombres
  tabs <- tablas_vigencia(mt)
  con <- file(path, "r", encoding = "UTF-8"); on.exit(close(con))
  h <- readLines(con, n = 1, warn = FALSE)
  h <- tolower(trimws(gsub('"', "", sub("^\ufeff", "", strsplit(h, sep, fixed = TRUE)[[1]]))))
  c_f <- which(h %in% c("fecha", "date"))[1];  c_t <- which(h == "ticker")[1]
  c_p <- which(h %in% c("cierre", "close"))[1]; c_v <- which(h == "version")[1]
  if (anyNA(c(c_f, c_t, c_p, c_v))) stop("Columnas inesperadas en ", path, ": ", paste(h, collapse = ","))
  cc <- rep("NULL", length(h))
  cc[c(c_f, c_t)] <- "character"; cc[c(c_p, c_v)] <- "numeric"
  R <- list(id = list(), day = list(), P = list(), ver = list(), dias = list())
  n_filas <- 0; n_sin_id <- 0; n_post <- 0; k <- 0
  repeat {
    d <- tryCatch(read.csv(con, header = FALSE, sep = sep, dec = dec, nrows = chunk,
                           colClasses = cc, col.names = h, na.strings = c("", "NA"),
                           comment.char = ""), error = function(e) NULL)
    if (is.null(d) || nrow(d) == 0) break
    k <- k + 1; n_filas <- n_filas + nrow(d)
    day <- fecha_a_num(d[[h[c_f]]])
    R$dias[[k]] <- unique(day[!is.na(day)])            # calendario (todas las filas)
    id <- asignar_id(trimws(d[[h[c_t]]]), day, tabs)   # ticker vigente -> id
    ok <- which(!is.na(id)); n_sin_id <- n_sin_id + (length(day) - length(ok))
    P <- d[[h[c_p]]][ok]; ver <- d[[h[c_v]]][ok]; id <- id[ok]; day <- day[ok]
    dentro <- !is.na(day) & day <= ult_lim[id]         # nada despues de ultimo_dia
    n_post <- n_post + sum(!dentro)
    R$id[[k]] <- id[dentro]; R$day[[k]] <- as.integer(day[dentro])
    R$P[[k]] <- P[dentro];   R$ver[[k]] <- ver[dentro]
    nr <- nrow(d); rm(d, day, id, P, ver, ok, dentro); gc(verbose = FALSE)
    msg(tag, "- bloque", k, "leido;", format(n_filas, big.mark = ","), "filas acumuladas")
    if (nr < chunk) break
  }
  list(id = unlist(R$id), day = unlist(R$day), P = unlist(R$P), ver = unlist(R$ver),
       dias = unique(unlist(R$dias)), n_filas = n_filas, n_sin_id = n_sin_id,
       n_post = n_post, scl = identical(tag, "SCL"))
}

msg("Leyendo precios_SCL.csv ...")
S_ <- procesar_precios(ruta("precios_SCL.csv"), ";", ",", "SCL")
msg("Leyendo precios_NYC.csv ...")
N_ <- procesar_precios(ruta("precios_NYC.csv"), ",", ".", "NYC")

# Calendario completo del fondo
dias_num   <- sort(unique(c(S_$dias, N_$dias)))
dias_fondo <- as.Date(dias_num, origin = "1970-01-01")
nd <- length(dias_num)
FILAS_SCL <- S_$n_filas; FILAS_NYC <- N_$n_filas

id  <- c(S_$id, N_$id); day <- c(S_$day, N_$day); P <- c(S_$P, N_$P); ver <- c(S_$ver, N_$ver)
scl <- c(rep(TRUE, length(S_$id)), rep(FALSE, length(N_$id)))
n_sin_id <- S_$n_sin_id + N_$n_sin_id; n_post <- S_$n_post + N_$n_post
rm(S_, N_); gc(verbose = FALSE)

# Duplicados (id, dia): se queda la version mas alta; filas ordenadas por id y fecha
key <- id * 1e6 + day
o <- order(key, ver)
id <- id[o]; day <- day[o]; P <- P[o]; scl <- scl[o]; key <- key[o]
keep <- !duplicated(key, fromLast = TRUE)
n_dup <- length(keep) - sum(keep)
id <- id[keep]; day <- day[keep]; P <- P[keep]; scl <- scl[keep]; key <- key[keep]
rm(o, keep, ver); gc(verbose = FALSE)
ok <- !is.na(P) & P > 0                                  # precio vacio o <= 0 no cuenta
n_pna <- sum(!ok)
id <- id[ok]; day <- day[ok]; P <- P[ok]; scl <- scl[ok]; key <- key[ok]; rm(ok)
di <- match(day, dias_num)                               # indice de dia del fondo
ids_con_precios <- unique(id)
msg("Filas tras filtro y dedup:", format(length(id), big.mark = ","), "| duplicadas:", n_dup,
    "| sin id:", n_sin_id, "| post-salida:", n_post, "| precio invalido:", n_pna)

# Tipo de cambio con LOCF (findInterval)
tc <- leer_auto(ruta("tipo_cambio.csv"))
tc_d <- fecha_a_num(tc[[1]]); tc_v <- anum(tc[[2]])
okt <- !is.na(tc_d) & !is.na(tc_v)
tc_d <- tc_d[okt]; tc_v <- tc_v[okt]
o <- order(tc_d); tc_d <- tc_d[o]; tc_v <- tc_v[o]
u <- !duplicated(tc_d, fromLast = TRUE); tc_d <- tc_d[u]; tc_v <- tc_v[u]
pos <- findInterval(dias_num, tc_d)
tc_fondo <- ifelse(pos > 0, tc_v[pmax(pos, 1)], NA_real_)
DIAS_FONDO_SIN_TC <- sum(!(dias_num %in% tc_d))
X <- rep(1, length(id)); X[scl] <- tc_fondo[di[scl]]     # NYC: X = 1

# Eventos corporativos (splits y dividendos)
ev <- leer_auto(ruta("eventos_corporativos.csv"))
ev$ticker <- trimws(ev$ticker); ev$tipo <- toupper(trimws(ev$tipo))
ev$day <- fecha_a_num(ev$fecha)
ev$valor <- anum(ev$valor)
ev$id <- asignar_id(ev$ticker, ev$day, tablas_vigencia(mae))
ev_key <- ev$id * 1e6 + ev$day
j <- findInterval(ev_key, key)                           # key ordenada y unica
ev$fila <- ifelse(j > 0 & !is.na(ev_key) & key[pmax(j, 1)] == ev_key, j, NA_integer_)
k_t <- rep(1, length(id)); D_t <- rep(0, length(id))
es <- !is.na(ev$fila) & grepl("^SPLIT", ev$tipo) & !is.na(ev$valor) & ev$valor > 0
if (any(es)) { a <- agrupar(ev$fila[es], ev$valor[es], producto = TRUE); k_t[a$fila] <- a$val }
ed <- !is.na(ev$fila) & grepl("^DIV", ev$tipo) & !is.na(ev$valor)
if (any(ed)) { a <- agrupar(ev$fila[ed], ev$valor[ed]); D_t[a$fila] <- a$val }
msg("Eventos sin fila de precio ese dia (se pierden):", sum(is.na(ev$fila)), "de", nrow(ev))

# Retorno en USD entre filas consecutivas del emisor, separado en precio y dividendo
#   r_precio = ((P_t*k_t)/X_t) / (P_prev/X_prev) - 1 ;  r_div = (D_t/X_t) / (P_prev/X_prev)
n_f <- length(id)
mismo <- c(FALSE, id[-1L] == id[-n_f])
den   <- P / X
r_pr  <- rep(NA_real_, n_f); r_dv <- rep(NA_real_, n_f)
r_pr[-1L] <- ((P * k_t) / X)[-1L] / den[-n_f] - 1
r_dv[-1L] <- (D_t / X)[-1L] / den[-n_f]
r_pr[!mismo] <- NA; r_dv[!mismo] <- NA
n_r_na <- sum(mismo & !(is.finite(r_pr) & is.finite(r_dv)))
if (n_r_na > 0) warning(n_r_na, " retornos no calculables (TC o precio faltante); se omiten")
con_ret <- is.finite(r_pr) & is.finite(r_dv)
id_r <- id[con_ret]; di_r <- di[con_ret]; r_pr <- r_pr[con_ret]; r_dv <- r_dv[con_ret]
r_tt <- r_pr + r_dv                                      # retorno total del emisor
ec_ev <- which(!is.na(ev$id) & ev$id %in% car$idx)       # eventos de emisores de la cartera
SPLITS_CARTERA <- sum(grepl("^SPLIT", ev$tipo[ec_ev]))
DIVIDENDOS_CARTERA <- sum(grepl("^DIV", ev$tipo[ec_ev]))
rm(den, P, k_t, D_t, X, mismo, key, day, di, id, scl, con_ret); gc(verbose = FALSE)

# Retorno final de los que salen de bolsa: primer dia del fondo posterior a ultimo_dia.
# Solo emisores que efectivamente aparecieron en precios.
sal$di_sal <- findInterval(sal$ult_n, dias_num) + 1L
sal <- sal[!is.na(sal$ret_f) & !is.na(sal$di_sal) & sal$di_sal <= nd &
           sal$idx %in% ids_con_precios, ]

# ---- Cuatro vectores diarios sobre el calendario completo --------------------
en_cart <- w_id[id_r] > 0
rp_precio <- sumar_por_dia(di_r[en_cart], w_id[id_r[en_cart]] * r_pr[en_cart], nd) +
             sumar_por_dia(sal$di_sal, w_id[sal$idx] * sal$ret_f, nd)
rp_div    <- sumar_por_dia(di_r[en_cart], w_id[id_r[en_cart]] * r_dv[en_cart], nd)
rp_total  <- rp_precio + rp_div
# Mercado equiponderado: todos los emisores con retorno ese dia (+ los que salen ese dia)
suma_m <- sumar_por_dia(di_r, r_tt, nd) + sumar_por_dia(sal$di_sal, sal$ret_f, nd)
cnt_m  <- tabulate(di_r, nd) + tabulate(sal$di_sal, nd)
rm_total <- ifelse(cnt_m > 0, suma_m / pmax(cnt_m, 1), 0)
rm(id_r, di_r, r_pr, r_dv, r_tt, en_cart, suma_m); gc(verbose = FALSE)
msg("Lector unificado listo. Dias del calendario:", nd, "| emisores en cartera:", sum(w_id > 0))

# =============================================================================
# 4a. MODULO D4: riesgo (VaR/ES), backtest y beta
# =============================================================================
tests_cob <- function(I, alfa) {
  out <- c(lr_uc = NA_real_, p_uc = NA_real_, lr_ind = NA_real_, p_ind = NA_real_,
           lr_cc = NA_real_, p_cc = NA_real_)
  I <- I[!is.na(I)]; Tn <- length(I)
  if (Tn < 1) return(out)
  x <- sum(I); p <- 1 - alfa; ph <- x / Tn
  lr_uc <- max(0, -2 * (xlogy(Tn - x, 1 - p) + xlogy(x, p)) +
                 2 * (xlogy(Tn - x, 1 - ph) + xlogy(x, ph)))
  out[c("lr_uc", "p_uc")] <- c(lr_uc, pchisq(lr_uc, 1, lower.tail = FALSE))
  if (Tn >= 2) {
    a <- I[-Tn]; b <- I[-1]
    n00 <- sum(a == 0 & b == 0); n01 <- sum(a == 0 & b == 1)
    n10 <- sum(a == 1 & b == 0); n11 <- sum(a == 1 & b == 1)
    p01 <- if (n00 + n01 > 0) n01 / (n00 + n01) else 0
    p11 <- if (n10 + n11 > 0) n11 / (n10 + n11) else 0
    pi1 <- (n01 + n11) / (n00 + n01 + n10 + n11)
    ll0 <- xlogy(n00 + n10, 1 - pi1) + xlogy(n01 + n11, pi1)
    ll1 <- xlogy(n00, 1 - p01) + xlogy(n01, p01) + xlogy(n10, 1 - p11) + xlogy(n11, p11)
    lr_ind <- max(0, 2 * (ll1 - ll0)); lr_cc <- lr_uc + lr_ind
    out[c("lr_ind", "p_ind", "lr_cc", "p_cc")] <-
      c(lr_ind, pchisq(lr_ind, 1, lower.tail = FALSE), lr_cc, pchisq(lr_cc, 2, lower.tail = FALSE))
  }
  out
}

calc_d4 <- function(rp_all, rm_all, dias_num, path_prm) {
  prm4 <- leer_auto(path_prm)
  alfa <- anum(prm4$alfa[1]);   v  <- as.integer(anum(prm4$ventana[1]))
  lam  <- anum(prm4$lambda[1]); ga <- anum(prm4$garch_alfa[1]); gb <- anum(prm4$garch_beta[1])
  inicio_d4 <- fecha_a_num(prm4$inicio[1])
  z <- qnorm(alfa)

  sel <- dias_num >= inicio_d4                         # fecha >= inicio
  rp  <- rp_all[sel]; mkt <- rm_all[sel]
  L   <- -rp                                           # perdida L_t = -r_p,t
  r   <- rp
  n   <- length(L)

  # Riesgo en toda la muestra
  VAR_HIST   <- unname(quantile(L, alfa))
  ES_HIST    <- mean(L[L >= VAR_HIST])
  VAR_NORMAL <- -mean(r) + sd(r) * z
  ES_NORMAL  <- -mean(r) + sd(r) * dnorm(z) / (1 - alfa)

  # RiskMetrics, GARCH(1,1) y FHS (varianzas indexadas t = 1..n+1)
  s2_rm <- rep(NA_real_, n + 1); s2_gh <- rep(NA_real_, n + 1)
  if (n >= v && v >= 2) {
    s2_0  <- var(r[1:v])
    omega <- (1 - ga - gb) * s2_0
    s2_rm[v + 1] <- s2_0; s2_gh[v + 1] <- s2_0
    for (t in v + 1 + seq_len(max(0, n - v))) {
      s2_rm[t] <- lam * s2_rm[t - 1] + (1 - lam) * r[t - 1]^2
      s2_gh[t] <- omega + ga * r[t - 1]^2 + gb * s2_gh[t - 1]
    }
  }
  sig_rm <- sqrt(s2_rm)
  VAR_RM_SIGUIENTE    <- z * sig_rm[n + 1]
  VAR_GARCH_SIGUIENTE <- z * sqrt(s2_gh[n + 1])
  e <- L / sig_rm[1:n]
  VAR_FHS_SIGUIENTE <- if (n - v + 1 >= v + 1)
    sig_rm[n + 1] * unname(quantile(e[(n - v + 1):n], alfa)) else NA_real_

  # Backtest de ventana movil
  tt   <- if (n > v) (v + 1):n else integer(0)
  tt_f <- if (n >= 2 * v + 1) (2 * v + 1):n else integer(0)
  bt_hist <- bt_es <- bt_norm <- bt_fhs <- rep(NA_real_, n)
  for (t in tt) {
    w <- L[(t - v):(t - 1)]
    q <- unname(quantile(w, alfa))
    bt_hist[t] <- q
    bt_es[t]   <- mean(w[w >= q])
    bt_norm[t] <- mean(w) + sd(w) * z
  }
  bt_rm <- z * sig_rm[1:n]
  bt_gh <- z * sqrt(s2_gh[1:n])
  for (t in tt_f) bt_fhs[t] <- sig_rm[t] * unname(quantile(e[(t - v):(t - 1)], alfa))
  bt_rm[-tt] <- NA; bt_gh[-tt] <- NA

  incum <- function(vv) ifelse(is.na(vv), NA_integer_, as.integer(L > vv))
  I_hist <- incum(bt_hist); I_norm <- incum(bt_norm); I_rm <- incum(bt_rm)
  I_gh   <- incum(bt_gh);   I_fhs  <- incum(bt_fhs)

  tk_h <- tests_cob(I_hist, alfa); tk_rm <- tests_cob(I_rm, alfa)
  tk_g <- tests_cob(I_gh, alfa);   tk_f  <- tests_cob(I_fhs, alfa)

  ES_BT_Z2 <- if (length(tt) > 0)
    sum(L[tt] * I_hist[tt] / bt_es[tt]) / (length(tt) * (1 - alfa)) - 1 else NA_real_

  # Contra el mercado
  RET_ACUM         <- prod(1 + rp) - 1
  RET_ACUM_MERCADO <- prod(1 + mkt) - 1
  BETA_MERCADO     <- if (n > 1 && isTRUE(var(mkt) > 0)) cov(rp, mkt) / var(mkt) else NA_real_
  VAR_HIST_ACTIVO  <- unname(quantile(mkt - rp, alfa))

  sm <- function(I) sum(I, na.rm = TRUE)
  c(VAR_HIST = VAR_HIST, ES_HIST = ES_HIST, VAR_NORMAL = VAR_NORMAL, ES_NORMAL = ES_NORMAL,
    VAR_RM_SIGUIENTE = VAR_RM_SIGUIENTE, VAR_GARCH_SIGUIENTE = VAR_GARCH_SIGUIENTE,
    VAR_FHS_SIGUIENTE = VAR_FHS_SIGUIENTE, N_DIAS = n, RET_ACUM = RET_ACUM,
    BT_N_OBS = length(tt), BT_INCUMPL_HIST = sm(I_hist), BT_INCUMPL_NORMAL = sm(I_norm),
    BT_INCUMPL_RM = sm(I_rm), BT_INCUMPL_GARCH = sm(I_gh),
    KUPIEC_LR = unname(tk_h["lr_uc"]), KUPIEC_PVALOR = unname(tk_h["p_uc"]),
    CHRIST_LR_IND = unname(tk_h["lr_ind"]), CHRIST_PVALOR_IND = unname(tk_h["p_ind"]),
    CHRIST_LR_CC = unname(tk_h["lr_cc"]), CHRIST_PVALOR_CC = unname(tk_h["p_cc"]),
    KUPIEC_PVALOR_RM = unname(tk_rm["p_uc"]), CHRIST_PVALOR_CC_RM = unname(tk_rm["p_cc"]),
    KUPIEC_PVALOR_GARCH = unname(tk_g["p_uc"]), CHRIST_PVALOR_CC_GARCH = unname(tk_g["p_cc"]),
    BT_N_OBS_FHS = length(tt_f), BT_INCUMPL_FHS = sm(I_fhs),
    KUPIEC_PVALOR_FHS = unname(tk_f["p_uc"]), ES_BT_Z2 = ES_BT_Z2,
    RET_ACUM_MERCADO = RET_ACUM_MERCADO, BETA_MERCADO = BETA_MERCADO,
    VAR_HIST_ACTIVO = VAR_HIST_ACTIVO)
}

# =============================================================================
# 4b. MODULO D5: curva NSS, opciones europeas y bonos
# =============================================================================
f1 <- function(m, tau) { x <- pmax(m, 1e-10) / tau; (1 - exp(-x)) / x }
nss_base <- function(m, t1, t2) {
  m <- pmax(m, 1e-10)
  cbind(1, f1(m, t1), f1(m, t1) - exp(-m / t1), f1(m, t2) - exp(-m / t2))
}
nss_z <- function(m, b, t1, t2) drop(nss_base(m, t1, t2) %*% b)

ajustar_curva <- function(d) {
  n_filas <- nrow(d)
  inst <- trimws(as.character(d$instrumento))
  ver  <- anum(d$version); ver[is.na(ver)] <- 0
  vmax <- ave(ver, inst, FUN = max)
  antigua <- ver < vmax                                  # solo la mayor version por instrumento
  d1 <- d[!antigua, , drop = FALSE]
  est <- tolower(trimws(as.character(d1$estado)))
  stale <- is.na(est) | est != "ok"                      # solo estado == "ok"
  u <- d1[!stale, , drop = FALSE]
  tasa <- anum(u$tasa)
  pct  <- tasa > 0.3                                     # umbral: tasas expresadas en %
  pct[is.na(pct)] <- FALSE
  tasa[pct] <- tasa[pct] / 100
  un  <- tolower(trimws(as.character(u$unidad)))
  esd <- grepl("^d", un); esm <- grepl("^m", un)
  pl  <- anum(u$plazo)
  m   <- ifelse(esd, pl / 365, ifelse(esm, pl / 12, pl))
  cv  <- tolower(trimws(as.character(u$convencion)))
  efe <- grepl("^efec", cv); nom <- grepl("^nom", cv)
  con <- !efe & !nom
  zc  <- ifelse(efe, log(1 + tasa), ifelse(nom, 2 * log(1 + tasa / 2), tasa))   # a continua
  N <- length(zc)
  tau1 <- seq(0.25, 5, by = 0.25); tau2 <- seq(5.5, 20, by = 0.5)
  best <- Inf; bb <- rep(0, 4); b1 <- NA; b2 <- NA
  for (a in tau1) for (b in tau2) {
    Xb <- nss_base(m, a, b)
    fit <- lm.fit(Xb, zc)
    cf <- fit$coefficients; cf[is.na(cf)] <- 0
    sse <- sum((zc - drop(Xb %*% cf))^2)
    if (sse < best - 1e-18) { best <- sse; bb <- cf; b1 <- a; b2 <- b }   # estricto: gana el primero
  }
  list(b = unname(bb), tau1 = b1, tau2 = b2, sse = best, N = N,
       rmse_pb = sqrt(best / N) * 10000,
       zfun = function(mm) nss_z(mm, bb, b1, b2),
       cal = c(FILAS_TASAS = n_filas, FILAS_VERSION_ANTIGUA = sum(antigua),
               FILAS_STALE = sum(stale), TASAS_USADAS = N, TASAS_EN_PORCENTAJE = sum(pct),
               PLAZOS_EN_DIAS = sum(esd), PLAZOS_EN_MESES = sum(esm), TASAS_CONTINUAS = sum(con),
               TASAS_EFECTIVAS = sum(efe), TASAS_NOMINAL_SEMESTRAL = sum(nom)))
}

# Fechas de cupon hacia atras desde el vencimiento (dia recortado a fin de mes)
fechas_cupon <- function(venc_n, frec, val_n) {
  ven <- as.Date(venc_n, origin = "1970-01-01")
  y <- as.integer(format(ven, "%Y")); m <- as.integer(format(ven, "%m")); dd <- as.integer(format(ven, "%d"))
  paso <- if (is.finite(frec) && frec > 0) round(12 / frec) else NA
  out <- venc_n
  if (is.na(paso) || paso < 1) return(out)
  k <- 1
  repeat {
    mm <- (y * 12 + (m - 1)) - k * paso
    yy <- as.integer(mm %/% 12); mo <- as.integer(mm %% 12 + 1)
    sig_y <- if (mo == 12L) yy + 1L else yy; sig_m <- if (mo == 12L) 1L else mo + 1L
    ult <- as.integer(format(as.Date(sprintf("%04d-%02d-01", sig_y, sig_m)) - 1, "%d"))
    f <- as.numeric(as.Date(sprintf("%04d-%02d-%02d", yy, mo, min(dd, ult))))
    if (f <= val_n || k > 5000) break
    out <- c(out, f); k <- k + 1
  }
  out
}

flujos_bonos <- function(bon, val_n) {
  vig <- bon$venc_n > val_n                              # bonos vencidos se descartan
  vig[is.na(vig)] <- FALSE
  tt <- numeric(0); cf <- numeric(0)
  for (i in which(vig)) {
    fr <- bon$frec[i]; fr_ok <- is.finite(fr) && fr > 0
    fc_i <- fechas_cupon(bon$venc_n[i], fr, val_n)
    c_i  <- rep(if (fr_ok) bon$nominal[i] * bon$cup[i] / fr else 0, length(fc_i))
    c_i[1] <- c_i[1] + bon$nominal[i]                    # al vencimiento tambien el nominal
    tt <- c(tt, (fc_i - val_n) / 365); cf <- c(cf, c_i)
  }
  list(t = tt, cf = cf, n_vig = sum(vig), n_venc = sum(!vig))
}
valor_flujos <- function(fl, zf, shift = 0) sum(fl$cf * exp(-(zf(fl$t) + shift) * fl$t))

calc_d5 <- function(rp_precio, rp_div, dias_num, path_prm, path_tasas, path_bonos) {
  prm5 <- leer_auto(path_prm)
  val_n    <- fecha_a_num(prm5$fecha_valoracion[1])
  inicio_n <- fecha_a_num(prm5$inicio[1])
  v_ven    <- as.integer(anum(prm5$ventana[1]))
  lam      <- anum(prm5$lambda[1]);  ga <- anum(prm5$garch_alfa[1]); gb <- anum(prm5$garch_beta[1])
  S0       <- anum(prm5$s0[1]);      k_put <- anum(prm5$k_put[1]);   T_opt <- anum(prm5$t[1])
  H_dias   <- as.integer(anum(prm5$horizonte_dias[1]))
  N_bin    <- as.integer(anum(prm5$n_binomial[1]))
  n_mc     <- as.integer(anum(prm5$n_mc[1]))
  semilla  <- as.integer(anum(prm5$semilla_mc[1]))
  shock_pb <- anum(prm5$shock_pb[1])

  # ---- Curva NSS ----
  tasas <- leer_auto(path_tasas, comentarios = TRUE)
  curva <- ajustar_curva(tasas)
  zfun  <- curva$zfun
  R_T   <- zfun(T_opt)
  msg("Curva NSS: tau1 =", curva$tau1, "tau2 =", curva$tau2, "RMSE(pb) =", round(curva$rmse_pb, 4))

  # ---- Subyacente: retornos de precio y dividendos con info <= fecha_valoracion ----
  muestra <- dias_num >= inicio_n & dias_num <= val_n
  rt <- rp_precio[muestra]
  dt <- rp_div[muestra]
  n  <- length(rt)
  Q_DIVIDENDOS <- log(1 + sum(tail(dt, 252)))
  SIGMA_HIST   <- sd(tail(rt, v_ven)) * sqrt(252)

  s2_rm <- rep(NA_real_, n + 1); s2_gh <- rep(NA_real_, n + 1)
  omega <- NA_real_
  if (n >= v_ven && v_ven >= 2) {
    s2_0  <- var(rt[1:v_ven])
    omega <- (1 - ga - gb) * s2_0
    s2_rm[v_ven + 1] <- s2_0; s2_gh[v_ven + 1] <- s2_0
    for (t in v_ven + 1 + seq_len(max(0, n - v_ven))) {
      s2_rm[t] <- lam * s2_rm[t - 1] + (1 - lam) * rt[t - 1]^2
      s2_gh[t] <- omega + ga * rt[t - 1]^2 + gb * s2_gh[t - 1]
    }
  }
  SIGMA_EWMA <- sqrt(252 * s2_rm[n + 1])
  vh <- numeric(H_dias); vh[1] <- s2_gh[n + 1]
  if (H_dias >= 2) for (hh in 2:H_dias) vh[hh] <- omega + (ga + gb) * vh[hh - 1]
  SIGMA_GARCH_T <- sqrt(252 * mean(vh))
  msg("D5: n =", n, "| q =", Q_DIVIDENDOS, "| sig hist/ewma/garch =", SIGMA_HIST, SIGMA_EWMA, SIGMA_GARCH_T)

  # ---- Opciones europeas ----
  K <- k_put * S0
  bs <- function(S, K, r, q, sig, Tt) {
    sq <- sig * sqrt(Tt)
    d1 <- (log(S / K) + (r - q + 0.5 * sig^2) * Tt) / sq; d2 <- d1 - sq
    list(put  = K * exp(-r * Tt) * pnorm(-d2) - S * exp(-q * Tt) * pnorm(-d1),
         call = S * exp(-q * Tt) * pnorm(d1) - K * exp(-r * Tt) * pnorm(d2), d1 = d1, d2 = d2)
  }
  b0 <- bs(S0, K, R_T, Q_DIVIDENDOS, SIGMA_GARCH_T, T_opt)
  BS_PUT <- b0$put; BS_CALL <- b0$call
  PARIDAD <- BS_CALL - BS_PUT - (S0 * exp(-Q_DIVIDENDOS * T_opt) - K * exp(-R_T * T_opt))

  dtt <- T_opt / N_bin
  u_c <- exp(SIGMA_GARCH_T * sqrt(dtt)); d_c <- 1 / u_c
  p_c <- (exp((R_T - Q_DIVIDENDOS) * dtt) - d_c) / (u_c - d_c)
  jj  <- 0:N_bin
  ST_b <- S0 * u_c^jj * d_c^(N_bin - jj)
  BIN_PUT <- exp(-R_T * T_opt) * sum(dbinom(jj, N_bin, p_c) * pmax(K - ST_b, 0))

  set.seed(semilla)
  n_par <- n_mc %/% 2
  Z <- rnorm(n_par)
  drift <- (R_T - Q_DIVIDENDOS - 0.5 * SIGMA_GARCH_T^2) * T_opt
  dif   <- SIGMA_GARCH_T * sqrt(T_opt)
  pago  <- 0.5 * (pmax(K - S0 * exp(drift + dif * Z), 0) + pmax(K - S0 * exp(drift - dif * Z), 0))
  MC_PUT <- exp(-R_T * T_opt) * mean(pago)
  MC_SE  <- exp(-R_T * T_opt) * sd(pago) / sqrt(n_par)

  sq <- SIGMA_GARCH_T * sqrt(T_opt)
  PUT_DELTA <- exp(-Q_DIVIDENDOS * T_opt) * (pnorm(b0$d1) - 1)
  PUT_GAMMA <- exp(-Q_DIVIDENDOS * T_opt) * dnorm(b0$d1) / (S0 * sq)
  PUT_VEGA  <- S0 * exp(-Q_DIVIDENDOS * T_opt) * dnorm(b0$d1) * sqrt(T_opt) / 100
  PROB_EJERCICIO <- pnorm(-b0$d2)

  BS_PUT_SIGMA_HIST <- bs(S0, K, R_T, Q_DIVIDENDOS, SIGMA_HIST, T_opt)$put
  BS_PUT_SIGMA_EWMA <- bs(S0, K, R_T, Q_DIVIDENDOS, SIGMA_EWMA, T_opt)$put
  PERDIDA_MAX_CUBIERTA <- (S0 - K + BS_PUT * exp(R_T * T_opt)) / S0

  fc <- function(Kc) bs(S0, Kc, R_T, Q_DIVIDENDOS, SIGMA_GARCH_T, T_opt)$call - BS_PUT
  COLLAR_K_CALL <- NA_real_
  lo <- S0; hi <- S0 * 2
  if (is.finite(fc(lo)) && fc(lo) > 0) {
    while (fc(hi) > 0 && hi < S0 * 1e4) hi <- hi * 2
    COLLAR_K_CALL <- uniroot(fc, c(lo, hi), tol = 1e-12)$root
  }

  # ---- Bonos ----
  bon <- leer_auto(path_bonos)
  bon$nominal <- anum(bon$nominal_usd_mm); bon$cup <- anum(bon$cupon_anual_pct) / 100
  bon$frec <- anum(bon$frecuencia); bon$venc_n <- fecha_a_num(bon$vencimiento)
  fl <- flujos_bonos(bon, val_n)
  N_BONOS_VIGENTES <- fl$n_vig; BONOS_VENCIDOS <- fl$n_venc
  hb <- 0.0001
  V0 <- valor_flujos(fl, zfun); Vp <- valor_flujos(fl, zfun, hb); Vm <- valor_flujos(fl, zfun, -hb)
  VALOR_BONOS <- V0
  DURACION_MOD <- (Vm - Vp) / (2 * V0 * hb)
  CONVEXIDAD   <- (Vp + Vm - 2 * V0) / (V0 * hb^2)
  DV01         <- (Vm - Vp) / 2
  dy <- shock_pb / 10000
  Vs <- valor_flujos(fl, zfun, dy)
  CAMBIO_SHOCK_REAL     <- (Vs - V0) / V0
  CAMBIO_SHOCK_DURACION <- -DURACION_MOD * dy
  CAMBIO_SHOCK_DUR_CONV <- -DURACION_MOD * dy + 0.5 * CONVEXIDAD * dy^2

  c(NSS_B0 = curva$b[1], NSS_B1 = curva$b[2], NSS_B2 = curva$b[3], NSS_B3 = curva$b[4],
    NSS_TAU1 = curva$tau1, NSS_TAU2 = curva$tau2, NSS_RMSE_PB = curva$rmse_pb, R_T = R_T,
    N_DIAS_HIST = n, Q_DIVIDENDOS = Q_DIVIDENDOS,
    SIGMA_HIST = SIGMA_HIST, SIGMA_EWMA = SIGMA_EWMA, SIGMA_GARCH_T = SIGMA_GARCH_T,
    BS_PUT = BS_PUT, BS_CALL = BS_CALL, PARIDAD = PARIDAD, BIN_PUT = BIN_PUT,
    MC_PUT = MC_PUT, MC_SE = MC_SE, PUT_DELTA = PUT_DELTA, PUT_GAMMA = PUT_GAMMA,
    PUT_VEGA = PUT_VEGA, PROB_EJERCICIO = PROB_EJERCICIO,
    BS_PUT_SIGMA_HIST = BS_PUT_SIGMA_HIST, BS_PUT_SIGMA_EWMA = BS_PUT_SIGMA_EWMA,
    PERDIDA_MAX_CUBIERTA = PERDIDA_MAX_CUBIERTA, COLLAR_K_CALL = COLLAR_K_CALL,
    N_BONOS_VIGENTES = N_BONOS_VIGENTES, BONOS_VENCIDOS = BONOS_VENCIDOS, VALOR_BONOS = VALOR_BONOS,
    DURACION_MOD = DURACION_MOD, CONVEXIDAD = CONVEXIDAD, DV01 = DV01,
    CAMBIO_SHOCK_REAL = CAMBIO_SHOCK_REAL, CAMBIO_SHOCK_DURACION = CAMBIO_SHOCK_DURACION,
    CAMBIO_SHOCK_DUR_CONV = CAMBIO_SHOCK_DUR_CONV, curva$cal)
}

# =============================================================================
# 4c. MODULO D6: habilidad vs suerte, GARCH y QLIKE
# =============================================================================
fecha_tbill <- function(x) {
  x <- gsub('"', "", trimws(as.character(x)))
  out <- rep(NA_real_, length(x))
  iso <- grepl("^[0-9]{4}-[0-9]{1,2}-[0-9]{1,2}", x)
  if (any(iso))  out[iso]  <- as.numeric(as.Date(substr(x[iso], 1, 10), "%Y-%m-%d"))
  sl <- !iso & grepl("/", x, fixed = TRUE)
  if (any(sl)) out[sl] <- as.numeric(as.Date(substr(x[sl], 1, 10), "%m/%d/%Y"))
  if (any(sl & is.na(out))) {
    w <- which(sl & is.na(out))
    out[w] <- as.numeric(as.Date(sub("[ T].*$", "", x[w]), "%m/%d/%Y"))
  }
  out
}

calc_d6 <- function(rp_all, rm_all, dias_num, path_prm, path_tbill) {
  prm6 <- leer_auto(path_prm)
  inicio_n <- fecha_a_num(prm6$inicio[1])
  fin_n    <- fecha_a_num(prm6$fin_estimacion[1])
  alfa <- anum(prm6$alfa[1]);   v   <- as.integer(anum(prm6$ventana[1]))
  lam  <- anum(prm6$lambda[1]); ga4 <- anum(prm6$garch_alfa_d4[1]); gb4 <- anum(prm6$garch_beta_d4[1])
  z <- qnorm(alfa)

  sel   <- dias_num >= inicio_n
  fch   <- dias_num[sel]
  rr    <- rp_all[sel]
  rmk   <- rm_all[sel]
  N     <- length(rr)
  is_dm <- fch <= fin_n
  n     <- sum(is_dm)
  N_OOS <- N - n
  if (n < 30) stop("Muestra dentro de muestra demasiado corta: ", n)

  # tasa libre de riesgo (tbill_3m.csv): desordenado, fechas MM/DD/YYYY, "." = faltante
  tb <- read.csv(path_tbill, stringsAsFactors = FALSE, colClasses = "character",
                 strip.white = TRUE, fileEncoding = "UTF-8-BOM")
  names(tb) <- toupper(trimws(names(tb)))
  c_d <- if ("DATE" %in% names(tb)) "DATE" else names(tb)[1]
  c_v <- if ("DTB3" %in% names(tb)) "DTB3" else names(tb)[2]
  tb_d <- fecha_tbill(tb[[c_d]])
  tb_v <- suppressWarnings(as.numeric(gsub(",", ".", trimws(tb[[c_v]]), fixed = TRUE)))
  tb_v[!is.finite(tb_v)] <- NA_real_
  valido <- !is.na(tb_d) & !is.na(tb_v)
  FILAS_TBILL     <- nrow(tb)
  TBILL_FALTANTES <- sum(!valido)
  td <- tb_d[valido]; tv <- tb_v[valido]
  o <- order(td); td <- td[o]; tv <- tv[o]
  u <- !duplicated(td, fromLast = TRUE); td <- td[u]; tv <- tv[u]
  pos <- findInterval(fch, td)
  if (any(pos == 0)) stop("Hay dias del fondo sin ninguna cotizacion previa de tbill_3m.csv")
  dtb3 <- tv[pos]
  DIAS_FONDO_SIN_TBILL <- sum(!(fch %in% td))
  rf   <- dtb3 / 100 / 252
  ex   <- rr  - rf
  exm  <- rmk - rf
  e  <- ex[is_dm]; em <- exm[is_dm]
  RF_PROMEDIO_PCT <- mean(dtb3[is_dm])

  # Habilidad o suerte (muestra DM)
  ebar <- mean(e)
  T_CLASICO <- ebar / (sd(e) / sqrt(n))
  L_nw <- floor(4 * (n / 100)^(2 / 9))
  wj <- function(j) 1 - j / (L_nw + 1)
  ec <- e - ebar
  gam <- function(j) sum(ec[(j + 1):n] * ec[1:(n - j)]) / n
  Vh <- gam(0)
  if (L_nw >= 1) for (j in 1:L_nw) Vh <- Vh + 2 * wj(j) * gam(j)
  T_NW <- ebar / sqrt(Vh / n)

  Xm <- cbind(1, em)
  XtXi <- solve(crossprod(Xm))
  bh <- as.vector(XtXi %*% crossprod(Xm, e))
  a_hat <- bh[1]; b_hat <- bh[2]
  u_hat <- as.vector(e - Xm %*% bh)
  ALFA_ANUAL <- 252 * a_hat; BETA <- b_hat
  s2u <- sum(u_hat^2) / (n - 2)
  V_cl <- s2u * XtXi
  T_ALFA_CLASICO <- a_hat / sqrt(V_cl[1, 1])
  Sm <- crossprod(Xm * u_hat)
  if (L_nw >= 1) for (j in 1:L_nw) {
    uu <- u_hat[(j + 1):n] * u_hat[1:(n - j)]
    Gj <- crossprod(Xm[(j + 1):n, , drop = FALSE] * uu, Xm[1:(n - j), , drop = FALSE])
    Sm <- Sm + wj(j) * (Gj + t(Gj))
  }
  V_nw <- XtXi %*% Sm %*% XtXi
  T_ALFA_NW <- a_hat / sqrt(V_nw[1, 1])
  T_BETA_NW <- b_hat / sqrt(V_nw[2, 2])

  # GARCH(1,1) por maxima verosimilitud en grilla (DM, media cero)
  rdm <- rr[is_dm]
  s0  <- var(rdm)
  ll_garch <- function(a, b, x, s0) {
    nn <- length(x); om <- (1 - a - b) * s0
    s2 <- numeric(nn); s2[1] <- s0; x2 <- x^2
    for (t in seq_len(nn - 1)) s2[t + 1] <- om + a * x2[t] + b * s2[t]
    -0.5 * sum(log(2 * pi) + log(s2) + x2 / s2)
  }
  ll_rm <- function(l, x, s0) {
    nn <- length(x); s2 <- numeric(nn); s2[1] <- s0; x2 <- x^2
    for (t in seq_len(nn - 1)) s2[t + 1] <- l * s2[t] + (1 - l) * x2[t]
    -0.5 * sum(log(2 * pi) + log(s2) + x2 / s2)
  }
  best <- -Inf; ga <- NA_real_; gb <- NA_real_
  for (ia in 1:30) {
    a <- ia / 100
    for (ib in 50:98) {
      b <- ib / 100
      if (round(a + b, 6) >= 0.995) next
      l <- ll_garch(a, b, rdm, s0)
      if (is.finite(l) && l > best) { best <- l; ga <- a; gb <- b }
    }
  }
  GARCH_PERSISTENCIA <- ga + gb
  GARCH_VIDA_MEDIA   <- log(0.5) / log(ga + gb)
  LOGVER_D4 <- ll_garch(ga4, gb4, rdm, s0)
  LOGVER_RM <- ll_rm(lam, rdm, s0)

  # Validacion fuera de muestra
  s2_rm <- numeric(N + 1); s2_gh <- numeric(N + 1)
  s2_rm[1] <- s0; s2_gh[1] <- s0
  om <- (1 - ga - gb) * s0
  for (t in 1:N) {
    s2_rm[t + 1] <- lam * s2_rm[t] + (1 - lam) * rr[t]^2
    s2_gh[t + 1] <- om + ga * rr[t]^2 + gb * s2_gh[t]
  }
  if (N_OOS > 0) {
    fm <- (n + 1):N
    h_hist <- sapply(fm, function(t) var(rr[max(1, t - v):(t - 1)]))
    h_rm <- s2_rm[fm]; h_gh <- s2_gh[fm]; rf_m <- rr[fm]
    qlike <- function(h) mean(log(h) + rf_m^2 / h)
    QLIKE_HIST <- qlike(h_hist); QLIKE_EWMA <- qlike(h_rm); QLIKE_GARCH <- qlike(h_gh)
    MEJOR_MODELO <- which.min(c(QLIKE_HIST, QLIKE_EWMA, QLIKE_GARCH))
    I_g <- as.integer(-rf_m > z * sqrt(h_gh))
    INCUMPL <- sum(I_g)
    Tn <- length(I_g); x <- INCUMPL; p <- 1 - alfa; ph <- x / Tn
    lr_uc <- max(0, -2 * (xlogy(Tn - x, 1 - p) + xlogy(x, p)) +
                      2 * (xlogy(Tn - x, 1 - ph) + xlogy(x, ph)))
    KUPIEC_P <- pchisq(lr_uc, 1, lower.tail = FALSE)
  } else {
    QLIKE_HIST <- QLIKE_EWMA <- QLIKE_GARCH <- NA_real_; MEJOR_MODELO <- NA_integer_
    INCUMPL <- 0L; KUPIEC_P <- NA_real_
  }
  VOL_GARCH_SIGUIENTE <- sqrt(252 * s2_gh[N + 1])

  c(N_IS = n, MEDIA_EXCESO = ebar, T_CLASICO = T_CLASICO, NW_LAGS = L_nw, T_NW = T_NW,
    ALFA_ANUAL = ALFA_ANUAL, BETA = BETA, T_ALFA_CLASICO = T_ALFA_CLASICO,
    T_ALFA_NW = T_ALFA_NW, T_BETA_NW = T_BETA_NW,
    GARCH_ALFA = ga, GARCH_BETA = gb, GARCH_PERSISTENCIA = GARCH_PERSISTENCIA,
    GARCH_VIDA_MEDIA = GARCH_VIDA_MEDIA, GARCH_LOGVER = best,
    LOGVER_D4 = LOGVER_D4, LOGVER_RM = LOGVER_RM, N_OOS = N_OOS,
    QLIKE_HIST = QLIKE_HIST, QLIKE_EWMA = QLIKE_EWMA, QLIKE_GARCH = QLIKE_GARCH,
    MEJOR_MODELO = MEJOR_MODELO, INCUMPL_GARCH_OOS = INCUMPL,
    KUPIEC_PVALOR_GARCH_OOS = KUPIEC_P, VOL_GARCH_SIGUIENTE = VOL_GARCH_SIGUIENTE,
    FILAS_TBILL = FILAS_TBILL, TBILL_FALTANTES = TBILL_FALTANTES,
    DIAS_FONDO_SIN_TBILL = DIAS_FONDO_SIN_TBILL, RF_PROMEDIO_PCT = RF_PROMEDIO_PCT)
}

# =============================================================================
# 5. EJECUCION DE LOS TRES MODULOS Y SALIDAS
# =============================================================================
msg("Modulo D4 ...")
d4 <- calc_d4(rp_total, rm_total, dias_num, ruta("parametros_riesgo.csv"))
msg("Modulo D5 ...")
d5 <- calc_d5(rp_precio, rp_div, dias_num, ruta("parametros_D5.csv"),
              ruta("tasas_mercado.csv"), ruta("bonos_fondo.csv"))
msg("Modulo D6 ...")
d6 <- calc_d6(rp_total, rm_total, dias_num, ruta("parametros_D6.csv"), ruta("tbill_3m.csv"))

nm4 <- c("N_DIAS", "RET_ACUM", "VAR_HIST", "ES_HIST", "VAR_NORMAL", "ES_NORMAL",
         "BT_INCUMPL_HIST", "KUPIEC_PVALOR", "CHRIST_PVALOR_CC", "BETA_MERCADO")
nm5 <- c("R_T", "Q_DIVIDENDOS", "SIGMA_HIST", "BS_PUT", "PUT_DELTA", "COLLAR_K_CALL",
         "VALOR_BONOS", "DURACION_MOD", "CONVEXIDAD", "CAMBIO_SHOCK_REAL")
nm6 <- c("T_CLASICO", "T_NW", "ALFA_ANUAL", "T_ALFA_NW", "GARCH_ALFA", "GARCH_BETA",
         "QLIKE_HIST", "QLIKE_EWMA", "QLIKE_GARCH", "MEJOR_MODELO")
stopifnot(all(nm4 %in% names(d4)), all(nm5 %in% names(d5)), all(nm6 %in% names(d6)))

res_v <- c(d4[nm4], d5[nm5], d6[nm6])
stopifnot(length(res_v) == 30)
resultados <- data.frame(metrica = names(res_v), valor = unname(res_v))
write.csv(resultados, ruta_out("resultados_E3.csv"), row.names = FALSE, quote = FALSE)

cal_v <- c(CAL_FILAS_SCL = FILAS_SCL, CAL_FILAS_NYC = FILAS_NYC, CAL_DIAS_FONDO = nd,
           CAL_PARES_DUPLICADOS = n_dup, CAL_FILAS_SIN_ID = n_sin_id,
           CAL_FILAS_POST_SALIDA = n_post, CAL_PRECIOS_INVALIDOS = n_pna,
           CAL_EMISORES_CON_CAMBIO_TICKER = sum(table(mae$id) > 1),
           CAL_DIAS_FONDO_SIN_TC = DIAS_FONDO_SIN_TC,
           CAL_SPLITS_CARTERA = SPLITS_CARTERA, CAL_DIVIDENDOS_CARTERA = DIVIDENDOS_CARTERA,
           CAL_EMISORES_CARTERA = sum(w_id > 0))
extra <- c(d4[setdiff(names(d4), nm4)], d5[setdiff(names(d5), nm5)],
           d6[setdiff(names(d6), nm6)], cal_v)
stopifnot(!anyDuplicated(names(extra)))
resumen <- data.frame(metrica = names(extra), valor = unname(extra))
write.csv(resumen, ruta_out("resumen_memo_E3.csv"), row.names = FALSE, quote = FALSE)

cat("\n================ resultados_E3.csv ================\n")
print(resultados, row.names = FALSE, digits = 10)
cat("\nTiempo total:", round(as.numeric(Sys.time() - t_ini, units = "secs"), 1), "seg\n")
