`%||%` <- function(x, y) if (is.null(x)) y else x

slugify <- function(x) {
  x <- tolower(x)
  x <- iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT")
  x <- gsub("[^a-z0-9]+", "-", x)
  x <- gsub("(^-|-$)", "", x)
  x
}

.safe_date <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x) || !nzchar(as.character(x))) {
    return(NULL)
  }
  d <- suppressWarnings(tryCatch(as.Date(as.character(x)), error = function(e) NA))
  if (is.na(d)) NULL else d
}

.month_es <- c("ene","feb","mar","abr","may","jun","jul","ago","sep","oct","nov","dic")

format_date_es <- function(x) {
  d <- .safe_date(x)
  if (is.null(d)) return("")
  m <- .month_es[as.integer(format(d, "%m"))]
  sprintf("%s %s", m, format(d, "%Y"))
}

medio_initials <- function(medio) {
  medio <- trimws(medio %||% "")
  if (!nzchar(medio)) return("?")
  words <- strsplit(medio, "\\s+")[[1]]
  if (length(words) >= 2) {
    toupper(paste0(substr(words[1], 1, 1), substr(words[2], 1, 1)))
  } else {
    toupper(substr(words[1], 1, 2))
  }
}

string_to_color <- function(s) {
  h <- sum(utf8ToInt(s %||% "x")) * 2654435761
  hue <- h %% 360
  sprintf("hsl(%d, 32%%, 45%%)", hue)
}

render_media_heading <- function(icon, title, n, noun_singular, noun_plural, show_count = TRUE) {
  noun <- if (n == 1) noun_singular else noun_plural
  cat('<div class="media-heading">')
  cat(sprintf('<i class="bi bi-%s media-heading-icon" aria-hidden="true"></i>', icon))
  cat(sprintf('<h2>%s</h2>', htmltools::htmlEscape(title)))
  if (show_count) {
    cat(sprintf(
      '<span class="media-heading-count">%d %s</span>',
      n, htmltools::htmlEscape(noun)
    ))
  }
  cat('</div>')
}

render_actividad <- function(items, revisores = list()) {
  rev_items <- lapply(revisores, function(x) {
    desde <- as.character(x$desde %||% "")
    list(
      medio = "",
      formato = "Revisión académica",
      tema = x$revista %||% "",
      fecha = if (grepl("^[0-9]{4}$", desde)) paste0(desde, "-01-01") else "",
      fecha_display = if (nzchar(desde)) paste("Revisor desde", desde) else "Revisor",
      url = x$url %||% "",
      imagen = "",
      logo = x$logo %||% "",
      tipo_actividad = "revision"
    )
  })
  
  items <- c(items, rev_items)
  if (length(items) == 0) return(invisible(NULL))
  
  items <- lapply(items, function(x) {
    if (is.null(x$tipo_actividad)) x$tipo_actividad <- "medio"
    x
  })
  
  date_vec <- vapply(items, function(x) {
    d <- .safe_date(x$fecha %||% "")
    if (is.null(d)) 0 else as.numeric(d)
  }, numeric(1))
  items <- items[order(-date_vec)]
  
  formatos_all <- vapply(items, function(x) x$formato %||% "Otros", character(1))
  formatos <- unique(formatos_all)
  counts <- table(formatos_all)
  formatos <- formatos[order(-as.integer(counts[formatos]))]
  
  years <- unique(vapply(items, function(x) {
    d <- .safe_date(x$fecha %||% "")
    if (is.null(d)) "" else format(d, "%Y")
  }, character(1)))
  years <- sort(years[nzchar(years)], decreasing = TRUE)
  
  cat('<div class="media-filterbar" aria-label="Filtros de actividad pública y profesional">')
  cat('<div class="media-search-wrap"><i class="bi bi-search" aria-hidden="true"></i><input id="media-search" type="search" placeholder="Buscar por medio, revista o tema…" autocomplete="off" aria-label="Buscar actividad"></div>')
  cat('<div class="media-format-filters">')
  cat('<button type="button" class="media-format-btn is-active" data-format="all">Todos</button>')
  for (f in formatos) {
    cat(sprintf(
      '<button type="button" class="media-format-btn" data-format="%s" style="--format-color:%s">%s</button>',
      htmltools::htmlEscape(slugify(f), attribute = TRUE),
      string_to_color(f),
      htmltools::htmlEscape(f)
    ))
  }
  cat('</div>')
  cat('<div class="media-filter-bottom">')
  cat('<label class="media-year-label" for="media-year">Año</label>')
  cat('<select id="media-year" aria-label="Filtrar por año"><option value="all">Todos los años</option>')
  for (y in years) cat(sprintf('<option value="%s">%s</option>', y, y))
  cat('</select>')
  cat(sprintf(
    '<span id="media-results-count" data-total="%d">%d resultados</span>',
    length(items), length(items)
  ))
  cat('</div></div>')
  
  row_limit <- 6
  
  for (f in formatos) {
    grupo <- items[formatos_all == f]
    color <- string_to_color(f)
    tiene_foto <- any(vapply(grupo, function(x) nzchar(x$imagen %||% ""), logical(1)))
    group_id <- slugify(f)
    
    cat(sprintf(
      '<div class="medios-group-heading" data-group-heading="%s" style="color:%s;border-color:%s33">%s <span>%d</span></div>',
      htmltools::htmlEscape(group_id, attribute = TRUE),
      color, color, htmltools::htmlEscape(f), length(grupo)
    ))
    
    if (tiene_foto) {
      cat(sprintf(
        '<div class="medios-mosaic" data-group="%s">',
        htmltools::htmlEscape(group_id, attribute = TRUE)
      ))
      
      for (i in seq_along(grupo)) {
        it <- grupo[[i]]
        medio  <- it$medio %||% ""
        tema   <- it$tema %||% ""
        fecha  <- if (nzchar(it$fecha_display %||% "")) it$fecha_display else format_date_es(it$fecha %||% "")
        d      <- .safe_date(it$fecha %||% "")
        year   <- if (is.null(d)) "" else format(d, "%Y")
        url    <- it$url %||% ""
        imagen <- it$imagen %||% ""
        label  <- if (nzchar(medio)) medio else tema
        
        attrs <- sprintf(
          ' data-media-item="1" data-format="%s" data-year="%s" data-default-hidden="%s"',
          htmltools::htmlEscape(group_id, attribute = TRUE),
          htmltools::htmlEscape(year, attribute = TRUE),
          if (i > row_limit) "true" else "false"
        )
        hidden_attr <- if (i > row_limit) ' hidden' else ''
        
        if (nzchar(url)) {
          cat(sprintf(
            '<a class="medios-card" href="%s" target="_blank" rel="noopener"%s%s>',
            htmltools::htmlEscape(url, attribute = TRUE), attrs, hidden_attr
          ))
        } else {
          cat(sprintf('<div class="medios-card"%s%s>', attrs, hidden_attr))
        }
        
        if (nzchar(imagen)) {
          cat(sprintf(
            '<div class="medios-card-img"><img src="%s" alt="%s"></div>',
            htmltools::htmlEscape(imagen, attribute = TRUE),
            htmltools::htmlEscape(label, attribute = TRUE)
          ))
        } else {
          cat(sprintf(
            '<div class="medios-card-img medios-card-img--fallback" style="background:%s">%s</div>',
            string_to_color(label), htmltools::htmlEscape(medio_initials(label))
          ))
        }
        
        cat('<div class="medios-card-body">')
        rol <- it$rol %||% ""
        meta_bits <- c(medio, fecha)
        meta_bits <- meta_bits[nzchar(meta_bits)]
        meta_txt <- htmltools::htmlEscape(paste(meta_bits, collapse = " · "))
        if (nzchar(meta_txt)) {
          cat(sprintf('<div class="medios-card-meta">%s</div>', meta_txt))
        }
        cat(sprintf('<div class="medios-card-title">%s</div>', htmltools::htmlEscape(tema)))
        if (nzchar(rol)) {
          rcolor <- string_to_color(rol)
          cat(sprintf(
            '<span class="medios-rol-badge" style="color:%s;background:%s1A">%s</span>',
            rcolor, rcolor, htmltools::htmlEscape(rol)
          ))
        }
        cat('</div>')
        cat(if (nzchar(url)) '</a>' else '</div>')
      }
      cat('</div>')
      
    } else {
      cat(sprintf(
        '<div class="medios-rows" data-group="%s">',
        htmltools::htmlEscape(group_id, attribute = TRUE)
      ))
      
      for (i in seq_along(grupo)) {
        it <- grupo[[i]]
        medio  <- it$medio %||% ""
        tema   <- it$tema %||% ""
        fecha  <- if (nzchar(it$fecha_display %||% "")) it$fecha_display else format_date_es(it$fecha %||% "")
        d      <- .safe_date(it$fecha %||% "")
        year   <- if (is.null(d)) "" else format(d, "%Y")
        url    <- it$url %||% ""
        logo   <- it$logo %||% ""
        label  <- if (nzchar(medio)) medio else tema
        
        attrs <- sprintf(
          ' data-media-item="1" data-format="%s" data-year="%s" data-default-hidden="%s"',
          htmltools::htmlEscape(group_id, attribute = TRUE),
          htmltools::htmlEscape(year, attribute = TRUE),
          if (i > row_limit) "true" else "false"
        )
        hidden_attr <- if (i > row_limit) ' hidden' else ''
        
        cat(sprintf('<div class="medios-row"%s%s>', attrs, hidden_attr))
        
        if (nzchar(logo)) {
          cat(sprintf(
            '<div class="medios-row-logo"><img src="%s" alt="%s"></div>',
            htmltools::htmlEscape(logo, attribute = TRUE),
            htmltools::htmlEscape(label, attribute = TRUE)
          ))
        } else {
          cat(sprintf(
            '<div class="medios-row-logo" style="background:%s">%s</div>',
            string_to_color(label), htmltools::htmlEscape(medio_initials(label))
          ))
        }
        
        cat('<div class="medios-row-body">')
        rol <- it$rol %||% ""
        meta_bits <- c(medio, fecha)
        meta_bits <- meta_bits[nzchar(meta_bits)]
        meta_txt <- htmltools::htmlEscape(paste(meta_bits, collapse = " · "))
        if (nzchar(meta_txt)) {
          cat(sprintf('<div class="medios-row-meta">%s</div>', meta_txt))
        }
        
        if (nzchar(url)) {
          cat(sprintf(
            '<a class="medios-row-title" href="%s" target="_blank" rel="noopener">%s</a>',
            htmltools::htmlEscape(url, attribute = TRUE),
            htmltools::htmlEscape(tema)
          ))
        } else {
          cat(sprintf('<div class="medios-row-title">%s</div>', htmltools::htmlEscape(tema)))
        }
        if (nzchar(rol)) {
          rcolor <- string_to_color(rol)
          cat(sprintf(
            '<span class="medios-rol-badge" style="color:%s;background:%s1A">%s</span>',
            rcolor, rcolor, htmltools::htmlEscape(rol)
          ))
        }
        cat('</div></div>')
      }
      cat('</div>')
    }
    
    if (length(grupo) > row_limit) {
      cat(sprintf(
        '<button type="button" class="medios-group-toggle" data-group="%s">Ver %d más de %s</button>',
        htmltools::htmlEscape(group_id, attribute = TRUE),
        length(grupo) - row_limit,
        htmltools::htmlEscape(tolower(f))
      ))
    }
  }
  
  invisible(NULL)
}


# ============================================================
# Colaboración con periódicos (filas con logo, como Investigación)
# ============================================================

prensa_tipo_color <- function(tipo) {
  switch(tipo,
         "Columna fija" = "#3D8B7D",
         "Colaboración puntual" = "#C9822F",
         "#6B4570"
  )
}

render_prensa <- function(items) {
  if (length(items) == 0) return(invisible(NULL))
  
  date_vec <- vapply(items, function(x) {
    d <- .safe_date(x$fecha %||% "")
    if (is.null(d)) 0 else as.numeric(d)
  }, numeric(1))
  items <- items[order(-date_vec)]
  
  render_media_heading("newspaper", "Colaboración con periódicos", length(items), "colaboración", "colaboraciones")
  cat('<div class="prensa-list">')
  
  limit <- 5
  
  for (i in seq_along(items)) {
    it <- items[[i]]
    
    periodico <- it$periodico %||% ""
    titulo    <- it$titulo %||% ""
    fecha     <- format_date_es(it$fecha %||% "")
    url       <- it$url %||% ""
    tipo      <- it$tipo %||% ""
    logo      <- it$logo %||% ""
    
    meta_bits <- c(periodico, fecha)
    meta_bits <- meta_bits[nzchar(meta_bits)]
    meta_txt <- paste(meta_bits, collapse = " · ")
    
    extra_attr <- if (i > limit) ' hidden' else ''
    cat(sprintf('<div class="prensa-item"%s>', extra_attr))
    
    if (nzchar(logo)) {
      cat(sprintf(
        '<div class="prensa-logo"><img src="%s" alt="%s"></div>',
        htmltools::htmlEscape(logo, attribute = TRUE), htmltools::htmlEscape(periodico)
      ))
    } else {
      cat(sprintf(
        '<div class="prensa-logo prensa-logo--fallback" style="background:%s">%s</div>',
        string_to_color(periodico), htmltools::htmlEscape(medio_initials(periodico))
      ))
    }
    
    cat('<div class="prensa-body">')
    cat('<div class="prensa-title-line">')
    if (nzchar(url)) {
      cat(sprintf(
        '<a class="prensa-title" href="%s" target="_blank" rel="noopener">%s</a>',
        htmltools::htmlEscape(url, attribute = TRUE), htmltools::htmlEscape(titulo)
      ))
    } else {
      cat(sprintf('<span class="prensa-title">%s</span>', htmltools::htmlEscape(titulo)))
    }
    if (nzchar(tipo)) {
      color <- prensa_tipo_color(tipo)
      cat(sprintf(
        '<span class="prensa-badge" style="color:%s;background:%s1A">%s</span>',
        color, color, htmltools::htmlEscape(tipo)
      ))
    }
    cat('</div>')
    if (nzchar(meta_txt)) {
      cat(sprintf('<div class="prensa-meta">%s</div>', htmltools::htmlEscape(meta_txt)))
    }
    cat('</div>')
    
    cat('</div>')
  }
  
  cat('</div>')
  
  if (length(items) > limit) {
    cat(sprintf(
      '<button type="button" class="prensa-toggle">Ver %d más</button>',
      length(items) - limit
    ))
  }
  
  invisible(NULL)
}


render_media_layout <- function(data) {
  render_actividad(data$apariciones %||% list())
  render_prensa(data$prensa %||% list())
  invisible(NULL)
}
