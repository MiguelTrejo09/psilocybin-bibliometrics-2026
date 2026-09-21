with open('02_bibliometrix_replication.R', 'r', newline='') as f:
    content = f.read()

# Fix triple backslash before dot to double backslash
content = content.replace(r'\\\.csv$', r'\\.csv$')
content = content.replace(r'\\\.txt$', r'\\.txt$')

with open('02_bibliometrix_replication.R', 'w', newline='') as f:
    f.write(content)

print('Fixed')
