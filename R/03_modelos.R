formula_logit_fraccional <- p_inseguro ~ ln_tam + sin_visitas + talleres + procesados + motivos_por_persona

estimar_logit_fraccional <- function(datos, ponderado = FALSE, tipo_vcov = "HC3") {
  tipo_vcov <- match.arg(tipo_vcov, c("HC0", "HC1", "HC2", "HC3"))
  requeridas <- c(all.vars(formula_logit_fraccional), if (ponderado) "n_resp")
  faltan <- setdiff(requeridas, names(datos))
  if (length(faltan)) {
    stop("Faltan variables para el modelo: ", paste(faltan, collapse = ", "), call. = FALSE)
  }
  if (!nrow(datos) || anyNA(datos[requeridas])) {
    stop("El modelo requiere observaciones completas y al menos un centro.", call. = FALSE)
  }
  if (any(datos$p_inseguro < 0 | datos$p_inseguro > 1)) {
    stop("La variable dependiente debe estar entre 0 y 1.", call. = FALSE)
  }
  if (ponderado && any(datos$n_resp <= 0)) {
    stop("Las ponderaciones n_resp deben ser positivas.", call. = FALSE)
  }

  formula_ajuste <- formula_logit_fraccional
  environment(formula_ajuste) <- environment()
  ponderacion <- if (ponderado) datos$n_resp else NULL
  ajuste <- stats::glm(
    formula_ajuste,
    data = datos,
    family = stats::quasibinomial(link = "logit"),
    weights = ponderacion
  )
  if (!isTRUE(ajuste$converged) || anyNA(stats::coef(ajuste))) {
    stop("El logit fraccional no convergió o produjo coeficientes no estimables.",
         call. = FALSE)
  }

  vcov_robusta <- sandwich::vcovHC(ajuste, type = tipo_vcov)
  if (any(!is.finite(vcov_robusta)) || any(diag(vcov_robusta) <= 0)) {
    stop("La matriz de covarianza robusta contiene valores no finitos o varianzas no positivas.",
         call. = FALSE)
  }
  estimaciones <- stats::coef(ajuste)
  errores <- sqrt(diag(vcov_robusta))
  grados_libertad <- stats::df.residual(ajuste)
  if (grados_libertad <= 0) {
    stop("No hay grados de libertad residuales para la inferencia.", call. = FALSE)
  }
  estadisticos <- estimaciones / errores
  critico <- stats::qt(0.975, df = grados_libertad)

  tabla <- data.frame(
    variable = names(estimaciones),
    estimacion = unname(estimaciones),
    ee_robusto = unname(errores),
    estadistico = unname(estadisticos),
    gl = grados_libertad,
    p = 2 * stats::pt(-abs(estadisticos), df = grados_libertad),
    ic_inferior = unname(estimaciones - critico * errores),
    ic_superior = unname(estimaciones + critico * errores),
    row.names = NULL
  )

  list(
    modelo = ajuste,
    vcov = vcov_robusta,
    resultados = tabla,
    ponderado = ponderado,
    tipo_vcov = tipo_vcov
  )
}

prueba_global_logit_fraccional <- function(estimacion, variables = NULL) {
  if (!is.list(estimacion) || is.null(estimacion$modelo) || is.null(estimacion$vcov)) {
    stop("La prueba global requiere una estimación con modelo y covarianza robusta.",
         call. = FALSE)
  }

  coeficientes <- stats::coef(estimacion$modelo)
  disponibles <- setdiff(names(coeficientes), "(Intercept)")
  if (!is.null(variables) &&
      (!is.character(variables) || !length(variables) || anyNA(variables) ||
       any(!nzchar(variables)) || anyDuplicated(variables))) {
    stop("`variables` debe contener nombres únicos de parámetros estimables.",
         call. = FALSE)
  }
  parametros <- if (is.null(variables)) disponibles else variables
  no_estimables <- setdiff(parametros, disponibles)
  if (length(no_estimables)) {
    stop("Parámetros no estimables en la prueba: ",
         paste(no_estimables, collapse = ", "), call. = FALSE)
  }
  gl_denominador <- stats::df.residual(estimacion$modelo)
  if (!length(parametros) || gl_denominador <= 0) {
    stop("La prueba global requiere predictores estimables y grados de libertad residuales.",
         call. = FALSE)
  }

  beta <- coeficientes[parametros]
  vcov <- estimacion$vcov[parametros, parametros, drop = FALSE]
  if (any(!is.finite(beta)) || any(!is.finite(vcov))) {
    stop("La prueba global requiere coeficientes y covarianzas finitos.",
         call. = FALSE)
  }

  gl_numerador <- length(parametros)
  estadistico <- as.numeric(crossprod(beta, solve(vcov, beta)) / gl_numerador)
  data.frame(
    estadistico = estadistico,
    gl_numerador = gl_numerador,
    gl_denominador = gl_denominador,
    p = stats::pf(
      estadistico, gl_numerador, gl_denominador, lower.tail = FALSE
    )
  )
}

sensibilidad_leave_one_out <- function(datos) {
  especificaciones <- list(
    "Sin ponderar" = FALSE,
    "Ponderado por n_resp" = TRUE
  )
  salida <- lapply(names(especificaciones), function(nombre) {
    ponderado <- especificaciones[[nombre]]
    do.call(rbind, lapply(seq_len(nrow(datos)), function(i) {
      ajuste <- estimar_logit_fraccional(datos[-i, , drop = FALSE],
                                         ponderado = ponderado)
      cbind(
        modelo = nombre,
        centro_excluido = as.character(datos$cpl_corto[i]),
        ajuste$resultados,
        row.names = NULL
      )
    }))
  })
  do.call(rbind, salida)
}

diagnosticos_influencia <- function(modelos, datos) {
  do.call(rbind, lapply(names(modelos), function(nombre) {
    ajuste <- modelos[[nombre]]$modelo
    cook <- stats::cooks.distance(ajuste)
    leverage <- stats::hatvalues(ajuste)
    n <- stats::nobs(ajuste)
    k <- ajuste$rank
    data.frame(
      modelo = nombre,
      centro_max_cook = as.character(datos$cpl_corto[which.max(cook)]),
      cook_max = max(cook),
      cook_umbral_4_n = 4 / n,
      centros_cook_sobre_umbral = sum(cook > 4 / n),
      centro_max_leverage = as.character(datos$cpl_corto[which.max(leverage)]),
      leverage_max = max(leverage),
      leverage_umbral_2k_n = 2 * k / n,
      centros_leverage_sobre_umbral = sum(leverage > 2 * k / n),
      row.names = NULL
    )
  }))
}

curva_discriminacion <- function(modelo, datos, puntos = 100) {
  variable <- "motivos_por_persona"
  covariables <- setdiff(all.vars(formula_logit_fraccional), c("p_inseguro", variable))
  rango <- seq(min(datos[[variable]], na.rm = TRUE),
               max(datos[[variable]], na.rm = TRUE),
               length.out = puntos)
  nuevos <- as.data.frame(lapply(covariables, function(v) rep(mean(datos[[v]], na.rm = TRUE), puntos)))
  names(nuevos) <- covariables
  nuevos[[variable]] <- rango
  nuevos <- nuevos[, all.vars(formula_logit_fraccional)[-1], drop = FALSE]

  X <- stats::model.matrix(stats::delete.response(stats::terms(modelo$modelo)), nuevos)
  eta <- as.vector(X %*% stats::coef(modelo$modelo))
  var_eta <- rowSums((X %*% modelo$vcov) * X)
  se_eta <- sqrt(pmax(var_eta, 0))
  critico <- stats::qt(0.975, df = stats::df.residual(modelo$modelo))

  data.frame(
    discriminacion = rango,
    predicha = stats::plogis(eta),
    inferior = stats::plogis(eta - critico * se_eta),
    superior = stats::plogis(eta + critico * se_eta)
  )
}

influencia_centros <- function(modelo, datos) {
  ajuste <- modelo$modelo
  cook <- stats::cooks.distance(ajuste)
  leverage <- stats::hatvalues(ajuste)
  n <- stats::nobs(ajuste)
  k <- ajuste$rank
  data.frame(
    centro = as.character(datos$cpl_corto),
    es_loja = datos$es_loja,
    n_resp = datos$n_resp,
    cook = cook,
    leverage = leverage,
    cook_umbral = 4 / n,
    leverage_umbral = 2 * k / n
  )
}
