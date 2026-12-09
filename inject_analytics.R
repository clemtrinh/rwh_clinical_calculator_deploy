args <- commandArgs(trailingOnly = TRUE)
page <- file.path(args[1], "index.html")

html <- paste(readLines(page, warn = FALSE), collapse = "\n")
tag  <- paste(readLines("analytics-snippet.html", warn = FALSE), collapse = "\n")

if (!grepl("</head>", html, fixed = TRUE)) stop("No </head> found in ", page)
if (grepl("googletagmanager.com", html, fixed = TRUE)) {
  message("Tag already present, nothing to do")
} else {
  html <- sub("</head>", paste0(tag, "\n</head>"), html, fixed = TRUE)
  writeLines(html, page)
  message("Analytics tag added to ", page)
}
