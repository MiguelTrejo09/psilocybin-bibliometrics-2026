lines <- readLines("data/references_integrated.bib", warn = FALSE, encoding = "UTF-8")
lines <- gsub("^\ufeff", "", lines)
entry_starts <- which(substr(lines, 1, 1) == "@")
cat("n entries by @:", length(entry_starts), "\n")
entry_ends <- c(entry_starts[-1] - 1L, length(lines))
block <- lines[entry_starts[1]:entry_ends[1]]
cat("block length:", length(block), "\n")
first <- block[1]
entry_type <- tolower(sub("^@([a-zA-Z]+)\\s*\\{.*$", "\\1", first))
cat("entry_type:", entry_type, "\n")
text <- paste(block, collapse = "\n")
text <- sub("^@[a-zA-Z]+\\s*\\{[^,]*,", "", text)
text <- sub("\\}\\s*$", "", text)
cat("text head (300 chars):\n")
cat(substr(text, 1, 300), "\n---\n")

fields <- list()
pos <- 1
n <- nchar(text)
iter <- 0
while (pos <= n && iter < 10) {
  iter <- iter + 1
  m <- regexpr("([a-zA-Z_][a-zA-Z0-9_]*)\\s*=\\s*", text, perl = TRUE)
  cat("iter", iter, "match pos:", m, "\n")
  if (m == -1) break
  field_name <- tolower(regmatches(text, m))
  cat("  field_name:", field_name, "\n")
  text <- substring(text, m + attr(m, "match.length"))
  n <- nchar(text)
  if (n == 0) break
  if (substr(text, 1, 1) == "{") {
    chars <- strsplit(text, "")[[1]]
    depth <- 0; end <- NA
    for (i in seq_along(chars)) {
      if (chars[i] == "{") depth <- depth + 1
      else if (chars[i] == "}") { depth <- depth - 1; if (depth == 0) { end <- i; break } }
    }
    if (is.na(end)) { value <- substring(text, 2); text <- "" }
    else { value <- substring(text, 2, end - 1); text <- substring(text, end + 1) }
  } else {
    end <- regexpr(",", text)
    if (end == -1) { value <- trimws(text); text <- "" }
    else { value <- trimws(substring(text, 1, end - 1)); text <- substring(text, end + 1) }
  }
  value <- gsub("[\r\n]+", " ", value)
  value <- trimws(value)
  cat("  value (60 chars):", substr(value, 1, 60), "\n")
  fields[[field_name]] <- value
  comma <- regexpr(",", text)
  if (comma == -1) break
  text <- substring(text, comma + 1)
  n <- nchar(text)
}
cat("Fields parsed:", paste(names(fields), collapse=", "), "\n")
