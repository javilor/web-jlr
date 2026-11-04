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
    return(as.Date("1900-01-01"))
  }
  x <- as.character(x)
  d <- suppressWarnings(tryCatch(as.Date(x), error = function(e) NA))
  if (is.na(d)) as.Date("1900-01-01") else d
}

research_cat_color <- function(cat) {
  switch(cat,
         "H2020" = "#2C3B4D",
         "Internacional" = "#8B3D4E",
         "#E07A1F"
  )
}

research_initials <- function(title) {
  m <- regmatches(title, regexpr("^[A-Za-zÁÉÍÓÚÑ0-9]{2,8}(?=[:.])", title, perl = TRUE))
  if (length(m) > 0 && nzchar(m) && toupper(m) == m) {
    return(toupper(substr(m, 1, 5)))
  }
  words <- strsplit(title, "\\s+")[[1]]
  small <- c("de","del","la","las","el","los","y","en","a","para","por","con","sobre","sin","al")
  sig <- words[!(tolower(words) %in% small)]
  sig <- sig[nzchar(sig)]
  if (length(sig) >= 2) {
    toupper(paste0(substr(sig[1], 1, 1), substr(sig[2], 1, 1)))
  } else if (length(sig) == 1) {
    toupper(substr(sig[1], 1, 2))
  } else {
    "?"
  }
}

# Option C: compact at-a-glance stats (category counts + how many as PI).
# Purely informational, not a filter.
render_research_stats <- function(talks) {
  cats <- vapply(talks, function(x) x$category %||% "Otros", character(1))
  cats[!nzchar(cats)] <- "Otros"
  roles <- vapply(talks, function(x) x$role %||% "", character(1))
  
  tbl <- sort(table(cats), decreasing = TRUE)
  ip_count <- sum(roles == "Investigador Principal")
  
  cat('<div class="research-stats">')
  for (cc in names(tbl)) {
    cat(sprintf(
      '<div class="research-stat"><span class="research-stat-n" style="color:%s">%d</span><span class="research-stat-label">%s</span></div>',
      research_cat_color(cc), tbl[[cc]], htmltools::htmlEscape(cc)
    ))
  }
  cat(sprintf(
    '<div class="research-stat"><span class="research-stat-n">%d</span><span class="research-stat-label">Como IP</span></div>',
    ip_count
  ))
  cat('</div>')
}

# Option A: pill filter bar (replaces the sidebar).
render_research_filterbar <- function(talks) {
  all_cats <- vapply(talks, function(x) x$category %||% "Otros", character(1))
  all_cats[!nzchar(all_cats)] <- "Otros"
  cats <- unique(all_cats)
  tbl <- table(all_cats)
  
  all_tags <- unlist(lapply(talks, function(x) unlist(x$keywords %||% list())), use.names = FALSE)
  all_tags <- trimws(as.character(all_tags))
  all_tags <- all_tags[nzchar(all_tags)]
  tag_tbl <- sort(table(all_tags), decreasing = TRUE)
  tags <- names(tag_tbl)
  
  cat('<div class="research-filter-wrap filter-system">')
  cat('<div class="research-filterbar research-filterbar--cats filter-chip-row">')
  cat(sprintf('<button type="button" class="research-pill filter-chip is-active" data-cat="">Todos <span class="filter-count">%d</span></button>', length(talks)))
  for (cc in cats) {
    cat(sprintf(
      '<button type="button" class="research-pill filter-chip" data-cat="%s">%s <span class="filter-count">%d</span></button>',
      htmltools::htmlEscape(slugify(cc)), htmltools::htmlEscape(cc), tbl[[cc]]
    ))
  }
  cat('</div>')
  
  if (length(tags) > 0) {
    cat('<div class="research-tag-dropdown filter-dropdown">')
    cat('<button type="button" class="research-tag-trigger filter-trigger" id="research-tag-trigger" aria-expanded="false"><i class="bi bi-tag-fill" aria-hidden="true"></i> Temas <i class="bi bi-chevron-down" aria-hidden="true"></i></button>')
    cat('<div class="research-tag-panel filter-panel" id="research-tag-panel" hidden>')
    cat(sprintf('<button type="button" class="research-tag-pill filter-option is-active" data-tag="">Todos <span class="filter-count">%d</span></button>', length(talks)))
    for (tt in tags) {
      cat(sprintf(
        '<button type="button" class="research-tag-pill filter-option" data-tag="%s">%s <span class="filter-count">%d</span></button>',
        htmltools::htmlEscape(slugify(tt)), htmltools::htmlEscape(tt), tag_tbl[[tt]]
      ))
    }
    cat('</div></div>')
  }
  cat('</div>')
}

render_talks <- function(talks){
  
  if (is.null(talks) || length(talks) == 0) {
    cat('<div class="research-empty">No hay entradas todavía.</div>')
    return(invisible(NULL))
  }
  
  render_research_stats(talks)
  render_research_filterbar(talks)
  
  date_vec <- vapply(talks, \(x) .safe_date(x$date_end %||% x$date %||% ""), as.Date("1900-01-01"))
  talks <- talks[order(-as.numeric(date_vec))]
  
  cat('<div class="research-list">')
  
  for (t in talks) {
    d     <- .safe_date(t$date %||% "")
    cc    <- t$category %||% "Otros"
    if (!nzchar(cc)) cc <- "Otros"
    title <- t$title %||% ""
    desc  <- t$description %||% ""
    venue <- t$venue %||% ""
    role  <- t$role %||% ""
    loc   <- t$location %||% ""
    logo  <- t$logo %||% ""
    pdf   <- t$pdf %||% ""
    website <- t$website %||% ""
    repository <- t$repository %||% ""
    related_pubs <- t$related_publications %||% list()
    
    color <- research_cat_color(cc)
    d_end <- .safe_date(t$date_end %||% "")
    y1 <- if (!identical(format(d, "%Y"), "1900")) format(d, "%Y") else ""
    y2 <- if (!identical(format(d_end, "%Y"), "1900")) format(d_end, "%Y") else ""
    year_label <- if (nzchar(y1) && nzchar(y2) && y1 != y2) {
      paste0(y1, "\u2013", y2)
    } else {
      y1
    }
    is_ip <- identical(role, "Investigador Principal")
    source_bits <- if (is_ip) {
      c(venue, loc)[nzchar(c(venue, loc))]
    } else {
      c(venue, loc, role)[nzchar(c(venue, loc, role))]
    }
    source_txt <- paste(c(year_label, source_bits)[nzchar(c(year_label, source_bits))], collapse = " · ")
    
    cat(sprintf(
      '<article class="research-card" data-cat="%s" data-tags="%s">',
      htmltools::htmlEscape(slugify(cc)),
      htmltools::htmlEscape(paste(vapply(unlist(t$keywords %||% list()), slugify, character(1)), collapse = " "))
    ))
    
    cat('<div class="research-row-main">')
    
    if (nzchar(logo)) {
      cat(sprintf(
        '<div class="research-logo"><img src="%s" alt="%s"></div>',
        htmltools::htmlEscape(logo), htmltools::htmlEscape(title)
      ))
    } else {
      cat(sprintf(
        '<div class="research-logo" style="background:%s">%s</div>',
        color, htmltools::htmlEscape(research_initials(title))
      ))
    }
    
    cat('<div class="research-info">')
    cat('<div class="research-title-line">')
    title_id <- paste0("title-", slugify(paste0(title, "-", t$date %||% "")))
    cat(sprintf('<span id="%s" class="research-title">%s</span>', title_id, htmltools::htmlEscape(title)))
    cat('<span class="research-badges">')
    if (is_ip) {
      cat('<span class="research-ip-badge" title="Investigador Principal"><i class="bi bi-star-fill" aria-hidden="true"></i>IP</span>')
    }
    cat(sprintf(
      '<span class="research-badge" style="color:%s;background:%s1A">%s</span>',
      color, color, htmltools::htmlEscape(cc)
    ))
    cat('</span>')
    cat('</div>')
    cat(sprintf('<button type="button" class="research-title-toggle" data-target="%s" hidden>Ver título completo</button>', title_id))
    if (nzchar(source_txt)) {
      cat(sprintf('<div class="research-source">%s</div>', htmltools::htmlEscape(source_txt)))
    }
    keywords <- t$keywords %||% list()
    if (nzchar(desc)) {
      desc_id <- paste0("desc-", slugify(paste0(title, "-", t$date %||% "")))
      cat(sprintf('<div id="%s" class="research-desc">%s</div>', desc_id, htmltools::htmlEscape(desc)))
      cat(sprintf('<button type="button" class="research-desc-toggle" data-target="%s" hidden>Más</button>', desc_id))
    }
    if (length(keywords) > 0) {
      kw_vec <- unlist(keywords)
      kw_vec <- kw_vec[nzchar(kw_vec)]
      if (length(kw_vec) > 0) {
        cat('<div class="research-keywords">')
        for (k in kw_vec) {
          cat(sprintf(
            '<span class="research-keyword"><i class="bi bi-tag-fill" aria-hidden="true"></i>%s</span>',
            htmltools::htmlEscape(k)
          ))
        }
        cat('</div>')
      }
    }
    cat('</div>')
    
    cat('</div>')
    
    ok <- vapply(related_pubs, \(u) nzchar(u %||% ""), logical(1))
    related_pubs <- related_pubs[ok]
    
    cat('<div class="research-results">')
    if (nzchar(pdf)) {
      cat(sprintf(
        '<a class="research-link" href="%s" target="_blank" rel="noopener"><i class="bi bi-file-earmark-text-fill" aria-hidden="true"></i><span>Informe (PDF)</span></a>',
        htmltools::htmlEscape(pdf)
      ))
    }
    if (nzchar(website)) {
      cat(sprintf(
        '<a class="research-link" href="%s" target="_blank" rel="noopener"><i class="bi bi-box-arrow-up-right" aria-hidden="true"></i><span>Web del proyecto</span></a>',
        htmltools::htmlEscape(website)
      ))
    }
    if (nzchar(repository)) {
      cat(sprintf(
        '<a class="research-link" href="%s" target="_blank" rel="noopener"><i class="bi bi-github" aria-hidden="true"></i><span>Repositorio</span></a>',
        htmltools::htmlEscape(repository)
      ))
    }
    for (i in seq_along(related_pubs)) {
      label <- if (length(related_pubs) > 1) sprintf("Publicación derivada %d", i) else "Publicación derivada"
      cat(sprintf(
        '<a class="research-link" href="%s" target="_blank" rel="noopener"><i class="bi bi-quote" aria-hidden="true"></i><span>%s</span></a>',
        htmltools::htmlEscape(related_pubs[[i]]), label
      ))
    }
    cat('</div>')
    
    cat('</article>')
  }
  
  cat('</div>')
  invisible(NULL)
}

render_research_layout <- function(talks) {
  render_talks(talks)
  invisible(NULL)
}


# ============================================================
# ACTIVIDAD ACADÉMICA: evaluación, asociaciones y grupos
# Datos: _data/actividad_academica.yml
# ============================================================
render_actividad_academica <- function(data, section_key = NULL) {
  if (is.null(data) || length(data) == 0) return(invisible(NULL))
  sections <- list(
    list(key = "evaluacion_cientifica", title = "Evaluación y edición científica", icon = "journal-check",
         intro = "Revisión académica, edición y evaluación de la investigación."),
    list(key = "asociaciones_academicas", title = "Asociaciones y redes académicas", icon = "people",
         intro = "Vínculos profesionales, comités y redes recogidos en la trayectoria académica."),
    list(key = "grupos_investigacion", title = "Grupos y actividad investigadora", icon = "diagram-3",
         intro = "Instituciones, responsabilidades y líneas de colaboración científica.")
  )
  if (!is.null(section_key)) sections <- Filter(function(s) identical(s$key, section_key), sections)
  esc <- function(x, attribute = FALSE) htmltools::htmlEscape(as.character(x), attribute = attribute)
  valid_url <- function(x) nzchar(x) && grepl("^https?://", x, ignore.case = TRUE)
  valid_image <- function(x) nzchar(x) && !grepl("^(javascript:|data:|//)", x, ignore.case = TRUE) &&
    (grepl("^https?://", x, ignore.case = TRUE) || !grepl(":", x, fixed = TRUE))
  initials <- function(name, supplied) {
    if (nzchar(supplied)) return(supplied)
    if (grepl("\\([[:alnum:]-]+\\)", name)) return(sub(".*\\(([[:alnum:]-]+)\\).*", "\\1", name))
    ""
  }
  cat('<div class="academic-activity academic-showcase">')
  for (section in sections) {
    items <- data[[section$key]] %||% list()
    if (!length(items)) next
    kind <- switch(section$key, evaluacion_cientifica = "review", asociaciones_academicas = "association", "group")
    cat(sprintf('<section class="academic-section academic-section--%s academic-section--%s" id="%s" aria-labelledby="academic-heading-%s">', section$key, kind, section$key, section$key))
    cat(sprintf('<header class="academic-section-header"><div class="academic-section-kicker"><i class="bi bi-%s" aria-hidden="true"></i> Actividad académica</div><h3 id="academic-heading-%s">%s</h3><p>%s</p></header>', section$icon, section$key, esc(section$title), esc(section$intro)))
    cat('<div class="academic-grid">')
    for (item in items) {
      raw <- function(key) {
        value <- item[[key]]
        if (is.null(value) || !length(value) || is.na(value[1])) "" else as.character(value[1])
      }
      name <- raw("nombre"); url <- raw("url"); logo <- raw("logo"); image <- raw("imagen")
      role <- raw("rol"); institution <- raw("institucion"); detail <- raw("detalle")
      description <- raw("descripcion"); status <- raw("vigencia")
      since <- raw("desde"); until <- raw("hasta")
      period <- if (nzchar(since) && nzchar(until)) paste(since, until, sep = "–") else if (nzchar(since)) paste("Desde", since) else if (nzchar(until)) paste("Hasta", until) else ""
      initials_text <- initials(name, raw("siglas"))
      has_image <- valid_image(image)
      has_logo <- valid_image(logo)
      if (kind == "group") {
        topics <- as.character(unlist(item$temas %||% list(), use.names = FALSE))
        topics <- topics[!is.na(topics) & nzchar(trimws(topics))]
        is_line <- raw("tipo") == "linea"
        has_more <- is_line || has_image || has_logo || nzchar(detail) || nzchar(description) || length(topics) > 0
        cat('<article class="academic-fold-row">')
        cat(sprintf('<h4 class="academic-fold-name">%s</h4>', if (is_line) "Líneas de investigación" else esc(name)))
        if (nzchar(institution)) cat(sprintf('<p class="academic-fold-institution">%s</p>', esc(institution)))
        if (nzchar(role)) cat(sprintf('<p class="academic-fold-role">%s</p>', esc(role)))
        cat('<div class="academic-fold-meta">')
        if (nzchar(period)) cat(sprintf('<span>%s</span>', esc(period)))
        if (nzchar(status)) cat(sprintf('<span>%s</span>', esc(status)))
        if (valid_url(url)) cat(sprintf('<a href="%s" target="_blank" rel="noopener noreferrer" aria-label="%s">Web <i class="bi bi-arrow-up-right" aria-hidden="true"></i></a>', esc(url, TRUE), esc(paste("Visitar web de", name), TRUE)))
        cat('</div>')
        if (has_more) {
          cat('<details class="academic-expand"><summary>Descripción y actividad</summary><div class="academic-expand-body">')
          if (has_image) {
            alt <- raw("imagen_alt")
            if (!nzchar(alt)) alt <- name
            cat(sprintf('<img class="academic-fold-photo" src="%s" alt="%s" loading="lazy">', esc(image, TRUE), esc(alt, TRUE)))
          }
          if (has_logo) cat(sprintf('<img class="academic-fold-logo" src="%s" alt="%s" loading="lazy">', esc(logo, TRUE), esc(paste("Logo de", name), TRUE)))
          if (is_line) cat(sprintf('<p>%s</p>', esc(name)))
          if (nzchar(detail)) cat(sprintf('<p>%s</p>', esc(detail)))
          if (nzchar(description)) cat(sprintf('<p>%s</p>', esc(description)))
          if (length(topics)) {
            cat('<ul class="academic-fold-topics" aria-label="Áreas de investigación">')
            for (topic in topics) cat(sprintf('<li>%s</li>', esc(topic)))
            cat('</ul>')
          }
          cat('</div></details>')
        }
        cat('</article>')
        next
      }
      item_kind <- if (kind == "group" && raw("tipo") == "linea") "line" else kind
      cat(sprintf('<article class="academic-card academic-card--%s%s%s">', item_kind, if (has_image) " academic-card--image" else "", if (has_logo) " academic-card--logo" else ""))
      cat('<div class="academic-visual">')
      if (has_image) {
        alt <- raw("imagen_alt")
        if (!nzchar(alt)) alt <- name
        cat(sprintf('<img class="academic-cover" src="%s" alt="%s" loading="lazy">', esc(image, TRUE), esc(alt, TRUE)))
      } else if (!has_logo) {
        cat(sprintf('<span class="academic-monogram" aria-hidden="true">%s</span>', if (nzchar(initials_text)) esc(initials_text) else sprintf('<i class="bi bi-%s" aria-hidden="true"></i>', section$icon)))
      }
      if (has_logo) cat(sprintf('<div class="academic-logo-wrap"><img class="academic-logo" src="%s" alt="%s" loading="lazy"></div>', esc(logo, TRUE), esc(paste("Logo de", name), TRUE)))
      cat('</div><div class="academic-card-content">')
      if (nzchar(role)) cat(sprintf('<p class="academic-role">%s</p>', esc(role)))
      if (item_kind == "line") {
        cat('<h4 class="academic-lines-title">Líneas de investigación</h4>')
        cat(sprintf('<p class="academic-line-title">%s</p>', esc(name)))
      } else if (item_kind == "review") {
        cat(sprintf('<h4 class="academic-name">%s</h4>', esc(name)))
      } else cat(sprintf('<h4 class="academic-name">%s</h4>', esc(name)))
      if (nzchar(institution)) cat(sprintf('<p class="academic-institution">%s</p>', esc(institution)))
      if (nzchar(detail)) cat(sprintf('<p class="academic-detail">%s</p>', esc(detail)))
      if (nzchar(description)) cat(sprintf('<p class="academic-description">%s</p>', esc(description)))
      topics <- as.character(unlist(item$temas %||% list(), use.names = FALSE))
      topics <- topics[!is.na(topics) & nzchar(trimws(topics))]
      if (length(topics)) {
        cat('<ul class="academic-topics" aria-label="Áreas de investigación">')
        for (topic in topics) cat(sprintf('<li>%s</li>', esc(topic)))
        cat('</ul>')
      }
      cat('<div class="academic-card-footer">')
      if (nzchar(period)) cat(sprintf('<span class="academic-period"><i class="bi bi-calendar3" aria-hidden="true"></i> %s</span>', esc(period)))
      if (nzchar(status)) cat(sprintf('<span class="academic-status">%s</span>', esc(status)))
      if (valid_url(url)) cat(sprintf('<a class="academic-visit" href="%s" target="_blank" rel="noopener noreferrer" aria-label="%s"><span class="academic-visit-label">Visitar web</span> <i class="bi bi-arrow-up-right" aria-hidden="true"></i></a>', esc(url, TRUE), esc(paste("Visitar web de", name), TRUE)))
      cat('</div></div></article>')
    }
    cat('</div></section>')
  }
  cat('</div>')
  invisible(NULL)
}
