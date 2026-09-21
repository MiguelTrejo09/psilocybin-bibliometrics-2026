import os

os.chdir(os.path.dirname(os.path.abspath(__file__)))

with open('02_bibliometrix_replication.R', 'r', encoding='utf-8') as f:
    lines = f.readlines()

# Line 69 (index 68): ER regex in loop
lines[68] = '      if (grepl("^ER\\s+-\\s*$", line)) next\n'

# Line 71 (index 70): tag regex + value extraction
lines[70] = '      if (grepl("^[A-Z0-9]{2,}\\s+-", line)) { tag <- trimws(substr(line, 1, 3)); value <- trimws(sub("^[A-Z0-9]{2,}\\s+-\\s*", "", line)); current_tag <- tag; out[[tag]] <- if (!is.null(out[[tag]])) paste(c(out[[tag]], value), collapse = "; ") else value }\n'

# Line 87 (index 86): MEDLINE tag regex + value extraction
lines[86] = '      if (grepl("^[A-Z]{2,4}\\s*-\\s", line)) { tag <- trimws(sub("-.*$", "", substr(line, 1, 5))); value <- trimws(sub("^[A-Z0-9]{2,4}\\s*-\\s*", "", line)); current_tag <- tag; out[[tag]] <- if (!is.null(out[[tag]])) paste(c(out[[tag]], value), collapse = "; ") else value }\n'

# Line 88 (index 87): MEDLINE continuation line regex
lines[87] = '      else if (grepl("^\\s{4,}", line) && !is.null(current_tag)) out[[current_tag]] <- paste(c(out[[current_tag]], trimws(line)), collapse = " ")\n'

with open('02_bibliometrix_replication.R', 'w', encoding='utf-8') as f:
    f.writelines(lines)

# Verify by reading back
with open('02_bibliometrix_replication.R', 'r', encoding='utf-8') as f:
    lines2 = f.readlines()

for i in [68, 70, 86, 87]:
    print(f"Line {i+1}: {lines2[i].rstrip()[:160]}")
