import re

with open('app.R', 'r', encoding='utf-8') as f:
    lines = f.readlines()

for i, line in enumerate(lines):
    if re.search(r'output\$[a-zA-Z0-9_]+\s*<-\s*reactive\(', line):
        print(f'Line {i+1}: {line.strip()}')
