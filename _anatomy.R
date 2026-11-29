# Draws the parts of a function, the way fun2debug's "Anatomy of a function"
# figure does (fun2debug/figs/function-anatomy.svg), but from the function's own
# code, so the drawing changes when the code does. Assumes the signature is on
# one line, which air keeps it to for short argument lists.

anatomy_parts <- function(lines) {
  lines <- lines[grep("<- function(", lines, fixed = TRUE)[1]:length(lines)]
  expr <- parse(text = lines, keep.source = TRUE)[[1]]
  body_refs <- attr(expr[[3]][[3]], "srcref")[-1]
  statements <- as.list(expr[[3]][[3]])[-1]
  n <- length(statements)
  is_middle <- vapply(
    statements,
    \(x) is.call(x) && identical(x[[1]], as.name("<-")),
    logical(1)
  ) &
    seq_len(n) < n
  last <- body_refs[[n]]
  returned <- statements[[n]]

  signature <- lines[1]
  fn_start <- regexpr("function(", signature, fixed = TRUE)
  args_end <- regexpr(") {", signature, fixed = TRUE)

  list(
    lines = lines,
    name = as.character(expr[[2]]),
    fn_col = fn_start,
    args = c(fn_start + 9, args_end - 1),
    args_text = substr(signature, fn_start + 9, args_end - 1),
    middle = lapply(body_refs[is_middle], \(r) c(line = r[[1]], col = r[[5]])),
    middle_names = vapply(
      statements[is_middle],
      \(x) as.character(x[[2]]),
      character(1)
    ),
    body = c(2, length(lines) - 1),
    last = c(first = last[[1]], last = last[[3]], col = last[[5]]),
    returned = if (is.name(returned)) {
      as.character(returned)
    } else {
      paste0(as.character(returned[[1]]), "()")
    }
  )
}

anatomy_svg <- function(lines, font_size = 16) {
  parts <- anatomy_parts(lines)
  lines <- parts$lines
  cw <- 0.602 * font_size
  lh <- round(font_size * 1.65)
  x0 <- 300
  y1 <- 230
  y <- \(i) y1 + (i - 1) * lh
  x <- \(col) x0 + (col - 1) * cw
  box_right <- x0 + max(nchar(lines)) * cw + 24
  width <- ceiling(box_right + 20)
  height <- y(length(lines)) + 60
  top <- \(i) y(i) - 1.15 * font_size
  band <- 1.55 * font_size

  esc <- \(s) gsub(">", "&gt;", gsub("<", "&lt;", gsub("&", "&amp;", s)))
  marker_id <- \(head) substr(gsub("[^a-z]", "", tolower(head)), 1, 8)
  rect <- function(x1, y1, x2, y2, fill, opacity) {
    sprintf(
      '<rect x="%.1f" y="%.1f" width="%.1f" height="%.1f" rx="5" fill="%s" opacity="%.2f"/>',
      x1,
      y1,
      x2 - x1,
      y2 - y1,
      fill,
      opacity
    )
  }
  # A heading, a description under it, and an arrow from `from` to each point
  # in `to`
  label <- function(head, desc, lx, ly, colour, from, to, anchor = "start") {
    descs <- vapply(
      seq_along(desc),
      \(i) {
        sprintf(
          '<text class="desc" x="%.1f" y="%.1f" text-anchor="%s" fill="#4a5160">%s</text>',
          lx,
          ly + 22 * i,
          anchor,
          esc(desc[i])
        )
      },
      character(1)
    )
    arrows <- vapply(
      to,
      \(point) {
        sprintf(
          '<path class="lead" stroke="%s" marker-end="url(#a-%s)" d="M %.1f,%.1f Q %.1f,%.1f %.1f,%.1f"/>',
          colour,
          marker_id(head),
          from[1],
          from[2],
          (from[1] + point[1]) / 2,
          from[2],
          point[1],
          point[2]
        )
      },
      character(1)
    )
    c(
      sprintf(
        '<text class="head" x="%.1f" y="%.1f" text-anchor="%s" fill="%s">%s</text>',
        lx,
        ly,
        anchor,
        colour,
        esc(head)
      ),
      descs,
      arrows
    )
  }

  n_middle <- length(parts$middle)
  heads <- c(
    "The name",
    "function()",
    "The arguments",
    if (n_middle > 1) "Intermediate values" else "An intermediate value",
    "The body",
    "The return value"
  )
  colours <- c("#178665", "#736EB2", "#C25502", "#8A6A00", "#666666", "#E0197F")
  markers <- vapply(
    seq_along(heads),
    \(i) {
      sprintf(
        '<marker id="a-%s" markerWidth="7" markerHeight="7" refX="5.5" refY="3" orient="auto"><path d="M0,0 L6,3 L0,6 Z" fill="%s"/></marker>',
        marker_id(heads[i]),
        colours[i]
      )
    },
    character(1)
  )

  name_end <- nchar(parts$name)
  middle_lines <- vapply(parts$middle, \(m) m[["line"]], numeric(1))
  last_lines <- parts$last[["first"]]:parts$last[["last"]]
  body_line <- floor((max(middle_lines) + parts$last[["first"]]) / 2)
  body_left <- x(3) - 8
  return_y <- (top(parts$last[["first"]]) + y(parts$last[["last"]])) / 2

  highlights <- c(
    rect(
      body_left,
      top(parts$body[1]) - 4,
      box_right - 12,
      y(parts$body[2]) + 0.45 * font_size + 4,
      "#666666",
      0.09
    ),
    rect(
      x(parts$last[["col"]]) - 4,
      top(parts$last[["first"]]),
      x(max(nchar(lines[last_lines])) + 1) + 4,
      y(parts$last[["last"]]) + 0.4 * font_size,
      "#E7298A",
      0.16
    ),
    rect(x(1) - 4, top(1), x(name_end + 1) + 2, top(1) + band, "#1B9E77", 0.18),
    rect(
      x(parts$fn_col) - 3,
      top(1),
      x(parts$fn_col + 8) + 1,
      top(1) + band,
      "#7570B3",
      0.18
    ),
    rect(
      x(parts$args[1]) - 3,
      top(1),
      x(parts$args[2] + 1) + 3,
      top(1) + band,
      "#D95F02",
      0.22
    ),
    unlist(Map(
      \(m, name) {
        rect(
          x(m[["col"]]) - 3,
          top(m[["line"]]),
          x(m[["col"]] + nchar(name)) + 3,
          top(m[["line"]]) + band,
          "#E6AB02",
          0.30
        )
      },
      parts$middle,
      parts$middle_names
    ))
  )

  code <- vapply(
    seq_along(lines),
    \(i) {
      sprintf(
        '<text class="code" xml:space="preserve" x="%.1f" y="%.1f" fill="#1b2733">%s</text>',
        x0,
        y(i),
        esc(lines[i])
      )
    },
    character(1)
  )

  middle_y <- mean(y(middle_lines)) - 10
  labels <- c(
    label(
      heads[1],
      "How you use it later.",
      20,
      96,
      colours[1],
      from = c(60, 128),
      to = list(c(x(name_end / 2 + 1), top(1) - 4))
    ),
    label(
      heads[2],
      "This is what makes a function.",
      x(parts$fn_col) - 40,
      60,
      colours[2],
      from = c(x(parts$fn_col), 92),
      to = list(c(x(parts$fn_col + 4), top(1) - 4))
    ),
    label(
      heads[3],
      "What can change each time you use it.",
      width - 20,
      140,
      colours[3],
      from = c(width - 80, 172),
      to = list(c(x(mean(parts$args)), top(1) - 4)),
      anchor = "end"
    ),
    label(
      heads[4],
      if (n_middle > 1) {
        "Names for part-way results."
      } else {
        "A name for a part-way result."
      },
      20,
      middle_y,
      colours[4],
      from = c(250, middle_y + 6),
      to = lapply(parts$middle, \(m) {
        c(x(m[["col"]]) - 6, top(m[["line"]]) + band / 2)
      })
    ),
    label(
      heads[5],
      "The code that runs.",
      20,
      y(body_line) - 4,
      colours[5],
      from = c(200, y(body_line) + 2),
      to = list(c(body_left - 4, y(body_line) - 4))
    ),
    label(
      heads[6],
      if (length(last_lines) == 1) {
        c("The last thing the body does,", "so this line.")
      } else {
        c("The last thing the body does,", "so all of this.")
      },
      20,
      return_y - 6,
      colours[6],
      from = c(250, return_y),
      to = list(c(x(parts$last[["col"]]) - 8, return_y))
    )
  )

  paste(
    c(
      sprintf(
        '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 %d %d" width="%d" height="%d">',
        width,
        height,
        width,
        height
      ),
      "<defs><style>",
      sprintf(
        ' .code{font-family:"DejaVu Sans Mono",Menlo,Consolas,monospace;font-size:%dpx}',
        font_size
      ),
      ' .head{font-family:"Helvetica Neue",Helvetica,Arial,sans-serif;font-size:19px;font-weight:bold}',
      ' .desc{font-family:"Helvetica Neue",Helvetica,Arial,sans-serif;font-size:16px}',
      " .lead{fill:none;stroke-width:2.1}",
      "</style>",
      markers,
      "</defs>",
      sprintf('<rect width="%d" height="%d" fill="#ffffff"/>', width, height),
      sprintf(
        '<rect x="%.1f" y="%.1f" width="%.1f" height="%.1f" rx="12" fill="#fbfbfb" stroke="#e6e8eb"/>',
        x0 - 20,
        top(1) - 14,
        box_right - x0 + 20,
        y(length(lines)) - top(1) + 30
      ),
      highlights,
      code,
      labels,
      "</svg>"
    ),
    collapse = "\n"
  )
}

anatomy_alt_text <- function(lines) {
  parts <- anatomy_parts(lines)
  sprintf(
    "The function %s, defined as function(%s), with six parts labelled in colour: the name, the keyword function, the arguments, %s called %s, the body, and the return value, which is the last line of the body, %s.",
    parts$name,
    parts$args_text,
    if (length(parts$middle) > 1) {
      "intermediate values"
    } else {
      "an intermediate value"
    },
    knitr::combine_words(parts$middle_names),
    parts$returned
  )
}

anatomy_size <- function(lines) {
  svg <- anatomy_svg(lines)
  as.numeric(strsplit(
    sub('.*viewBox="0 0 ([0-9]+ [0-9]+)".*', "\\1", svg),
    " "
  )[[1]])
}

# Draw it as a plot, so knitr saves it like any other figure. Give the chunk
# fig-asp from anatomy_asp(), so the drawing fills it
anatomy_asp <- function(lines) {
  size <- anatomy_size(lines)
  size[2] / size[1]
}

draw_anatomy <- function(lines) {
  bitmap <- rsvg::rsvg_nativeraster(
    charToRaw(anatomy_svg(lines)),
    width = 2 * anatomy_size(lines)[1]
  )
  grid::grid.newpage()
  grid::grid.raster(bitmap)
}
