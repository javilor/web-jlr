# R/pub_render.R

`%||%` <- function(x, y) if (is.null(x)) y else x

slugify <- function(x) {
  x <- tolower(x)
  x <- iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT")
  x <- gsub("[^a-z0-9]+", "-", x)
  x <- gsub("(^-|-$)", "", x)
  x
}

type_label <- function(x) {
  labels <- c(
    articulo = "Artículos",
    libro    = "Libros",
    capitulo = "Capítulos de libros",
    informe  = "Informes"
  )
  
  labels[[x]] %||% tools::toTitleCase(x)
}

# Singular form used on the small per-item badge (type_label above is the
# plural used as the section heading).
type_badge_label <- function(x) {
  labels <- c(
    articulo = "Artículo",
    libro    = "Libro",
    capitulo = "Capítulo",
    informe  = "Informe"
  )
  labels[[x]] %||% tools::toTitleCase(x)
}

normalize_publications <- function(pubs) {
  lapply(pubs, function(p) {
    p$type       <- p$type       %||% "otros"
    p$categories <- p$categories %||% list()
    p
  })
}

render_authors <- function(authors, orcid_icon_src = "images/orcid.svg") {
  if (is.null(authors) || length(authors) == 0) return("")
  
  out <- vapply(authors, function(a) {
    if (is.character(a)) {
      return(sprintf(
        '<span class="author">%s</span>',
        htmltools::htmlEscape(a)
      ))
    }
    
    name <- htmltools::htmlEscape(a$name %||% "")
    oid  <- a$orcid %||% ""
    
    if (nzchar(oid)) {
      url <- paste0("https://orcid.org/", htmltools::htmlEscape(oid))
      
      sprintf(
        '<span class="author">%s <a class="orcid" href="%s" target="_blank" rel="noopener" aria-label="ORCID"><img class="orcid-icon" src="%s" alt="ORCID"></a></span>',
        name,
        url,
        htmltools::htmlEscape(orcid_icon_src)
      )
    } else {
      sprintf('<span class="author">%s</span>', name)
    }
  }, FUN.VALUE = character(1))
  
  paste(out, collapse = ", ")
}

# ---------------------------------------------------------------------------
# COinS: an invisible <span> with OpenURL metadata that citation managers
# (Zotero, Mendeley...) auto-detect on the page. No visible button needed --
# the browser extension shows its own "save" icon when it finds one of these.
# ---------------------------------------------------------------------------
render_coins <- function(b) {
  type      <- b$type %||% ""
  title     <- b$title %||% ""
  year      <- as.character(b$year %||% "")
  publisher <- b$publisher %||% ""
  authors   <- b$authors %||% list()

  author_names <- vapply(authors, function(a) {
    if (is.character(a)) a else (a$name %||% "")
  }, character(1))

  kv <- c("ctx_ver=Z39.88-2004")

  if (type == "articulo") {
    kv <- c(kv,
      "rft_val_fmt=info:ofi/fmt:kev:mtx:journal",
      "rft.genre=article",
      paste0("rft.atitle=", title),
      paste0("rft.jtitle=", publisher)
    )
  } else if (type == "capitulo") {
    kv <- c(kv,
      "rft_val_fmt=info:ofi/fmt:kev:mtx:book",
      "rft.genre=bookitem",
      paste0("rft.atitle=", title),
      paste0("rft.btitle=", publisher)
    )
  } else {
    kv <- c(kv,
      "rft_val_fmt=info:ofi/fmt:kev:mtx:book",
      "rft.genre=book",
      paste0("rft.btitle=", title),
      paste0("rft.pub=", publisher)
    )
  }

  if (nzchar(year)) kv <- c(kv, paste0("rft.date=", year))
  for (nm in author_names) {
    if (nzchar(nm)) kv <- c(kv, paste0("rft.au=", nm))
  }

  title_attr <- paste(kv, collapse = "&")
  sprintf('<span class="Z3988" title="%s"></span>', htmltools::htmlEscape(title_attr))
}

# Data-URI .bib download link built straight from the stored bibtex string --
# works with any citation manager's "Import File" (Zotero, Mendeley, EndNote,
# JabRef...), no server-side file needed.
render_bib_download <- function(bibtex, key) {
  if (!nzchar(bibtex)) return("")
  encoded <- utils::URLencode(bibtex, reserved = TRUE)
  sprintf(
    '<a class="pub-download-bib" href="data:application/x-bibtex;charset=utf-8,%s" download="%s.bib"><i class="bi bi-journal-bookmark-fill" aria-hidden="true"></i> Save to Zotero/Mendeley</a>',
    encoded, key
  )
}

pub_type_color <- function(type) {
  colors <- c(
    articulo = "#E07A1F",
    libro    = "#2C3B4D",
    capitulo = "#3D8B7D",
    informe  = "#8B3D4E"
  )
  colors[[type]] %||% "#666666"
}

pub_type_icon <- function(type) {
  icons <- c(
    articulo = "file-text-fill",
    libro    = "journal-bookmark-fill",
    capitulo = "bookmark-fill",
    informe  = "clipboard-data-fill"
  )
  icons[[type]] %||% "file-earmark-fill"
}

render_publications_nav <- function(pubs) {
  types_all <- vapply(pubs, function(x) x$type %||% "otros", character(1))
  types <- unique(types_all)

  cat('<div class="pub-type-pills">')
  cat(sprintf(
    '<button type="button" class="pub-type-pill is-active" data-type="">Todas <span class="pub-pill-count">%d</span></button>',
    length(pubs)
  ))
  for (tt in types) {
    color <- pub_type_color(tt)
    n <- sum(types_all == tt)
    cat(sprintf(
      '<button type="button" class="pub-type-pill" data-type="%s" style="--pill-color:%s">%s <span class="pub-pill-count">%d</span></button>',
      htmltools::htmlEscape(tt), color, htmltools::htmlEscape(type_label(tt)), n
    ))
  }
  cat('</div>')
}

# Category filter as a dropdown (trigger button + 3-column panel), styled
# differently from the "Filtrar por área" dropdown on Docencia (purple,
# tag icon, multi-column list instead of wrapped pills) even though the
# open/close mechanic is the same pattern.
render_category_sidebar <- function(pubs) {
  cats_all <- unlist(lapply(pubs, function(x) x$categories %||% list()))
  cats_all <- cats_all[nzchar(cats_all)]
  cats <- sort(unique(cats_all))

  if (length(cats) == 0) return(invisible(NULL))

  cat('<div class="pub-cat-dropdown">')
  cat('<button type="button" class="pub-cat-trigger" id="pub-cat-trigger" aria-expanded="false"><i class="bi bi-tag-fill" aria-hidden="true"></i> Categorías <i class="bi bi-chevron-down" aria-hidden="true"></i></button>')
  cat('<div class="pub-cat-panel" id="pub-cat-panel" hidden>')
  cat(sprintf(
    '<button type="button" class="cat-link is-active" data-cat="">Todas <span class="pub-pill-count">%d</span></button>',
    length(pubs)
  ))
  for (cc in cats) {
    n <- sum(cats_all == cc)
    cat(sprintf(
      '<button type="button" class="cat-link" data-cat="%s">%s <span class="pub-pill-count">%d</span></button>',
      htmltools::htmlEscape(slugify(cc)),
      htmltools::htmlEscape(cc), n
    ))
  }
  cat('</div>')
  cat('</div>')
}

render_publications_layout <- function(pubs) {
  cat('<div class="pub-filters-row">')
  render_publications_nav(pubs)
  render_category_sidebar(pubs)
  cat('</div>')
  render_publications(pubs)
  invisible(NULL)
}

render_publications <- function(items, type = NULL) {
  if (!is.null(type)) {
    items <- items[vapply(items, function(x) (x$type %||% "") == type, logical(1))]
  }
  
  items <- items[order(
    vapply(items, function(b) as.numeric(b$year %||% 0), numeric(1)),
    decreasing = TRUE
  )]
  
  for (b in items) {
    title       <- b$title %||% ""
    subtitle    <- b$subtitle %||% ""
    authors     <- render_authors(b$authors)
    publisher   <- b$publisher %||% ""
    year        <- as.character(b$year %||% "")
    abstract    <- b$abstract %||% ""
    pdf         <- b$pdf %||% ""
    replication <- b$replication %||% ""
    bibtex      <- b$bibtex %||% ""
    bib         <- b$bib %||% ""
    cats        <- as.character(b$categories %||% list())
    type        <- b$type %||% "otros"
    color       <- pub_type_color(type)
    
    key <- slugify(paste0(title, "-", year))
    
    cats_slug <- paste(
      vapply(cats, slugify, FUN.VALUE = character(1)),
      collapse = " "
    )
    
    cat(sprintf(
      '<article class="pub-row" data-cats="%s" data-type="%s" style="--row-color:%s">',
      htmltools::htmlEscape(cats_slug),
      htmltools::htmlEscape(type),
      color
    ))

    # invisible COinS metadata for Zotero/Mendeley auto-detection
    cat(render_coins(b))

    cat('<div class="pub-row-main">')
    cat(sprintf(
      '<div class="pub-icon" style="background:%s"><i class="bi bi-%s" aria-hidden="true"></i></div>',
      color, pub_type_icon(type)
    ))
    cat('<div class="pub-info">')

    cat(sprintf(
      '<span class="pub-badge" style="color:%s;background:%s1A">%s</span>',
      color, color, htmltools::htmlEscape(type_badge_label(type))
    ))
    
    cat(sprintf(
      '<div class="pub-title">%s</div>',
      htmltools::htmlEscape(title)
    ))
    
    if (nzchar(subtitle)) {
      cat(sprintf(
        '<div class="pub-subtitle">%s</div>',
        htmltools::htmlEscape(subtitle)
      ))
    }
    
    if (nzchar(publisher) || (nzchar(year) && year != "NA")) {
      source_txt <- paste0(
        htmltools::htmlEscape(publisher),
        if (nzchar(publisher) && nzchar(year) && year != "NA") " · " else "",
        if (year != "NA") htmltools::htmlEscape(year) else ""
      )
      
      cat(sprintf('<div class="pub-source">%s</div>', source_txt))
    }
    
    if (nzchar(authors)) {
      cat(sprintf('<div class="pub-authors">%s</div>', authors))
    }
    
    if (length(cats) > 0) {
      cat('<div class="pub-cats pub-cats-row">')
      
      for (c in cats) {
        cat(sprintf(
          '<button type="button" class="pub-chip" data-cat="%s" style="--chip-color:%s">%s</button>',
          htmltools::htmlEscape(slugify(c)), color, htmltools::htmlEscape(c)
        ))
      }
      
      cat('</div>')
    }

    cat('</div>')
    cat('</div>')
    
    cat('<div class="pub-actions" style="background:', color, '0D">', sep = "")
    
    if (nzchar(pdf)) {
      cat(sprintf(
        '<a class="pub-download" href="%s" target="_blank" rel="noopener" download style="color:%s"><i class="bi bi-file-earmark-arrow-down-fill" aria-hidden="true"></i> Descargar</a>',
        htmltools::htmlEscape(pdf), color
      ))
    }
    
    if (nzchar(replication)) {
      cat(sprintf(
        '<a class="pub-replication" href="%s" target="_blank" rel="noopener" style="color:%s"><i class="bi bi-database-fill-gear" aria-hidden="true"></i> Data replication</a>',
        htmltools::htmlEscape(replication), color
      ))
    }
    
    if (nzchar(bibtex)) {
      cat(sprintf(
        '<button type="button" class="pub-toggle" data-target="cite-%s" style="color:%s"><i class="bi bi-quote" aria-hidden="true"></i> Citation</button>',
        key, color
      ))
    } else if (nzchar(bib)) {
      cat(sprintf(
        '<a class="pub-cite-link" href="%s" target="_blank" rel="noopener" download style="color:%s"><i class="bi bi-quote" aria-hidden="true"></i> Cite</a>',
        htmltools::htmlEscape(bib), color
      ))
    }
    
    if (nzchar(abstract)) {
      cat(sprintf(
        '<button type="button" class="pub-toggle" data-target="abs-%s" style="color:%s">Abstract</button>',
        key, color
      ))
    }
    
    cat('</div>')
    
    cat('<div class="pub-panels">')
    
    if (nzchar(bibtex)) {
      cat(sprintf(
        '<div id="cite-%s" class="pub-panel pub-panel-cite" hidden><pre class="pub-bibtex">%s</pre>%s</div>',
        key,
        htmltools::htmlEscape(bibtex),
        render_bib_download(bibtex, key)
      ))
    }
    
    if (nzchar(abstract)) {
      cat(sprintf(
        '<div id="abs-%s" class="pub-panel pub-panel-abstract" hidden><div class="pub-abstract-body">%s</div></div>',
        key,
        htmltools::htmlEscape(abstract)
      ))
    }
    
    cat('</div>')
    cat('</article>')
  }
  
  invisible(NULL)
}
