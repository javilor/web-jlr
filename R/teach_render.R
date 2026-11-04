`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}


# ============================================================
# Utilidades
# ============================================================

slugify <- function(x) {
  x <- tolower(x)
  x <- iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT")
  x <- gsub("[^a-z0-9]+", "-", x)
  x <- gsub("(^-|-$)", "", x)
  x
}


# Convierte cualquier formato de year en partes individuales.
#
# Admite:
# "2012–2013"
# "2012–2013; 2017–2018"
# c("2012–2013", "2017–2018")
#
split_year_parts <- function(y) {
  
  if (is.null(y) || length(y) == 0) {
    return(character(0))
  }
  
  y <- unlist(y, use.names = FALSE)
  y <- as.character(y)
  
  y <- y[!is.na(y)]
  y <- trimws(y)
  y <- y[nzchar(y)]
  
  if (length(y) == 0) {
    return(character(0))
  }
  
  parts <- unlist(
    strsplit(
      y,
      "\\s*;\\s*"
    ),
    use.names = FALSE
  )
  
  parts <- trimws(parts)
  parts <- parts[nzchar(parts)]
  
  unique(parts)
}


# Extrae inicio y final de un curso académico.
#
# "2012–2013" -> c(2012, 2013)
# "2012"      -> c(2012, 2013)
#
parse_year_range <- function(y) {
  
  nums <- regmatches(
    y,
    gregexpr("[0-9]{4}", y)
  )[[1]]
  
  if (
    length(nums) == 0 ||
    identical(nums, character(0))
  ) {
    return(c(
      start = NA_real_,
      end   = NA_real_
    ))
  }
  
  nums <- as.numeric(nums)
  
  if (length(nums) == 1) {
    return(c(
      start = nums[1],
      end   = nums[1] + 1
    ))
  }
  
  c(
    start = nums[1],
    end   = nums[length(nums)]
  )
}


# Compacta años consecutivos, pero conserva huecos.
#
# Ejemplo:
#
# 2012–2013
# 2013–2014
# 2017–2018
#
# -> "2012–2014; 2017–2018"
#
compact_years <- function(years) {
  
  parts <- split_year_parts(years)
  
  if (length(parts) == 0) {
    return("")
  }
  
  ranges <- t(
    vapply(
      parts,
      parse_year_range,
      numeric(2)
    )
  )
  
  ranges <- as.data.frame(ranges)
  
  ranges <- ranges[
    !is.na(ranges$start) &
      !is.na(ranges$end),
    ,
    drop = FALSE
  ]
  
  if (nrow(ranges) == 0) {
    return("")
  }
  
  # Orden cronológico
  ranges <- ranges[
    order(
      ranges$start,
      ranges$end
    ),
    ,
    drop = FALSE
  ]
  
  
  # Fusionar tramos consecutivos o solapados
  merged <- list()
  
  current_start <- ranges$start[1]
  current_end   <- ranges$end[1]
  
  
  if (nrow(ranges) > 1) {
    
    for (i in 2:nrow(ranges)) {
      
      next_start <- ranges$start[i]
      next_end   <- ranges$end[i]
      
      
      # Si el siguiente comienza donde acaba el anterior,
      # son cursos consecutivos.
      if (next_start <= current_end) {
        
        current_end <- max(
          current_end,
          next_end
        )
        
      } else {
        
        merged[[length(merged) + 1]] <- c(
          start = current_start,
          end   = current_end
        )
        
        current_start <- next_start
        current_end   <- next_end
      }
    }
  }
  
  
  # añadir último bloque
  merged[[length(merged) + 1]] <- c(
    start = current_start,
    end   = current_end
  )
  
  
  labels <- vapply(
    merged,
    function(z) {
      
      paste0(
        as.integer(z["start"]),
        "–",
        as.integer(z["end"])
      )
      
    },
    character(1)
  )
  
  
  paste(
    labels,
    collapse = "; "
  )
}


# Año final más reciente.
#
# "2012–2013; 2017–2018" -> 2018
#
extract_end_year <- function(y) {
  
  parts <- split_year_parts(y)
  
  if (length(parts) == 0) {
    return(0)
  }
  
  ends <- vapply(
    parts,
    function(z) {
      parse_year_range(z)["end"]
    },
    numeric(1)
  )
  
  ends <- ends[!is.na(ends)]
  
  if (length(ends) == 0) {
    return(0)
  }
  
  max(ends)
}


# ============================================================
# Puntos por año académico (para el diseño de tarjeta con
# "un punto por curso académico impartido")
# ============================================================

# A partir del year ya compactado (que puede traer huecos separados
# por "; "), calcula qué años académicos concretos se impartió.
# "2012–2013; 2017–2018" -> covered = {2012, 2017}, min=2012, max=2017
# "2015–2023"            -> covered = {2015..2022}, min=2015, max=2022
teaching_year_info <- function(y) {
  
  parts <- split_year_parts(y)
  
  if (length(parts) == 0) {
    return(NULL)
  }
  
  ranges <- lapply(parts, parse_year_range)
  
  covered <- unlist(
    lapply(
      ranges,
      function(r) {
        if (is.na(r["start"]) || is.na(r["end"])) return(numeric(0))
        seq(r["start"], r["end"] - 1)
      }
    ),
    use.names = FALSE
  )
  
  covered <- sort(unique(covered[!is.na(covered)]))
  
  if (length(covered) == 0) {
    return(NULL)
  }
  
  list(
    min = min(covered),
    max = max(covered),
    covered = covered
  )
}


# Pinta la fila de puntos: uno por año académico entre el primero y el
# último impartido, relleno si ese año se dio, hueco si no.
render_year_dots <- function(y) {
  
  info <- teaching_year_info(y)
  
  if (is.null(info)) {
    return(invisible(NULL))
  }
  
  count <- length(info$covered)
  
  cat('<div class="teach-yeardots">')
  
  cat(sprintf(
    '<span class="teach-yearlabel">%d</span>',
    info$min
  ))
  
  for (yy in info$min:info$max) {
    cls <- if (yy %in% info$covered) "teach-yeardot" else "teach-yeardot is-gap"
    cat(sprintf('<span class="%s"></span>', cls))
  }
  
  cat(sprintf(
    '<span class="teach-yearlabel">%d</span>',
    info$max
  ))
  
  summary <- if (count == 1) "1 curso" else sprintf("%d cursos", count)
  
  cat(sprintf(
    '<span class="teach-yearcount">%s</span>',
    htmltools::htmlEscape(summary)
  ))
  
  cat('</div>')
}


# ============================================================
# Normalización
# ============================================================

normalize_teaching <- function(items) {
  
  items <- lapply(
    items,
    function(it) {
      
      it$type     <- it$type     %||% "Otros"
      it$center   <- it$center   %||% "Sin centro"
      it$course   <- it$course   %||% ""
      it$year     <- it$year     %||% ""
      it$programs <- it$programs %||% list()
      it$areas    <- it$areas    %||% list()
      
      it
    }
  )
  
  group_teaching_items(items)
}


# ============================================================
# Agrupar asignaturas iguales
# ============================================================

group_teaching_items <- function(items) {
  
  key <- vapply(
    items,
    function(x) {
      
      paste(
        x$primary_area %||% "",
        x$type   %||% "",
        x$center %||% "",
        x$course %||% "",
        sep = "___"
      )
      
    },
    character(1)
  )
  
  
  grouped <- split(
    items,
    key
  )
  
  
  lapply(
    grouped,
    function(g) {
      
      first <- g[[1]]
      
      
      # --------------------------------------------------------
      # Años
      # --------------------------------------------------------
      
      years <- unlist(
        lapply(
          g,
          function(x) x$year %||% ""
        ),
        use.names = FALSE
      )
      
      
      first$year <- compact_years(years)
      
      
      # --------------------------------------------------------
      # Programas
      # --------------------------------------------------------
      
      programs <- unique(
        unlist(
          lapply(
            g,
            function(x) x$programs %||% list()
          ),
          use.names = FALSE
        )
      )
      
      programs <- as.character(programs)
      programs <- programs[
        !is.na(programs) &
          nzchar(programs)
      ]
      
      
      # --------------------------------------------------------
      # Áreas
      # --------------------------------------------------------
      
      areas <- unique(
        unlist(
          lapply(
            g,
            function(x) x$areas %||% list()
          ),
          use.names = FALSE
        )
      )
      
      areas <- as.character(areas)
      areas <- areas[
        !is.na(areas) &
          nzchar(areas)
      ]
      
      
      first$programs <- as.list(
        sort(programs)
      )
      
      first$areas <- as.list(
        sort(areas)
      )
      
      
      first
    }
  )
}


# ============================================================
# Navegación superior
# ============================================================


# Vista de docencia por área principal (configuración en YAML)
.teach_text <- function(x) {
  htmltools::htmlEscape(paste(as.character(unlist(x %||% "", use.names=FALSE)), collapse=", "))
}

render_teaching_areas <- function(items, config) {
  cfg <- config$areas
  area_ids <- vapply(items, function(it) as.character(it$primary_area %||% ""), character(1))
  known <- vapply(cfg, function(a) a$id, character(1))
  unknown <- setdiff(unique(area_ids), known)
  if (length(unknown)) stop("Áreas sin configurar: ", paste(unknown, collapse=", "))
  n_courses <- length(items)
  n_areas <- length(cfg)
  year_values <- unlist(lapply(items, function(it) split_year_parts(it$year %||% "")), use.names=FALSE)
  year_numbers <- as.numeric(unlist(regmatches(year_values, gregexpr("[0-9]{4}", year_values))))
  year_numbers <- year_numbers[is.finite(year_numbers)]
  years_label <- if (length(year_numbers)) paste0(min(year_numbers), "–", max(year_numbers)) else "—"
  cat('<section class="jlr-doc" aria-label="Docencia por áreas de conocimiento">')
  cat(sprintf('<div class="jlr-doc-stats"><div><strong>%02d</strong><span>Cursos y recursos</span></div><div><strong>%02d</strong><span>Áreas temáticas</span></div><div><strong>%s</strong><span>Periodo de docencia</span></div></div>', n_courses, n_areas, htmltools::htmlEscape(years_label)))
  cat('<div class="jlr-doc-section"><h2>Áreas de conocimiento</h2></div>')
  cat('<div class="jlr-doc-areas">')
  for (i in seq_along(cfg)) {
    area <- cfg[[i]]$name
    idx <- which(area_ids == cfg[[i]]$id)
    if (!length(idx)) next
    group <- items[idx]
    ends <- vapply(group, function(x) extract_end_year(x$year %||% ""), numeric(1))
    ends[!is.finite(ends)] <- 0
    group <- group[order(-ends)]
    cat(sprintf('<details class="jlr-doc-card" id="area-%s">', slugify(area)))
    cat(sprintf('<summary><span class="jlr-doc-num">%02d</span><span class="jlr-doc-cardtitle"><strong>%s</strong><small>%d cursos</small></span><span class="jlr-doc-chevron" aria-hidden="true"></span></summary>', i, htmltools::htmlEscape(area), length(group)))
    cat('<div class="jlr-doc-entries">')
    for (it in group) {
      cat('<article class="jlr-doc-entry">')
      cat(sprintf('<div class="jlr-doc-meta"><span>%s</span><span>%s</span></div>', .teach_text(it$type), .teach_text(it$year)))
      cat(sprintf('<h3>%s</h3>', .teach_text(it$course)))
      cat(sprintf('<p>%s</p>', .teach_text(it$center)))
      programs <- as.character(unlist(it$programs %||% list(), use.names=FALSE))
      programs <- programs[!is.na(programs) & nzchar(programs)]
      if (length(programs)) cat(sprintf('<p class="jlr-doc-programs">%s</p>', htmltools::htmlEscape(paste(programs, collapse=" · "))))
      cat('</article>')
    }
    cat('</div></details>')
  }
  cat('</div></section>')
  invisible(NULL)
}
