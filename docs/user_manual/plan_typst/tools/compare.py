"""Compare the words of one section of the Word manual with its Typst version.

Usage: python3 -I compare.py <repo> <document.xml> <first heading> <next heading> <section.typ>
  e.g. compare.py . build/manual_work/docx/word/document.xml "2.2" "2.3" docs/user_manual/chapters/...
Headings are given by their number; "Appendix A" and "end" also work. Order is ignored, as are
the column titles, references to tables, figures and appendices, and typed captions numbers.
Exit code 1 if words are missing or added.
"""
import collections
import pathlib
import re
import subprocess
import sys
import tempfile
import xml.etree.ElementTree as ET

W = '{http://schemas.openxmlformats.org/wordprocessingml/2006/main}'
SYMBOL = {'f0b9': '≠', 'f061': 'α', 'f072': 'ρ'}
REFS = r'\b(?:Table|Tables|Figure|Figures|Fig\.?)\s+\d\.\d\b|\bAppendix [AB]\b|\bREF\b'
TITLES = {'Code', 'Format', 'Description', 'Repeat Count', 'Data Only Required If:', 'Notes', 'Variable Name'}


def text_of(node):
    """Paragraph text without text boxes, which are listed separately."""
    out = []
    def walk(n):
        for x in n:
            if x.tag in (W + 'txbxContent', W + 'pPr') or x.tag.endswith('}Fallback'):
                continue
            if x.tag == W + 't':
                out.append(x.text or '')
            elif x.tag in (W + 'tab', W + 'br'):
                out.append(' ')
            elif x.tag == W + 'sym':
                out.append(SYMBOL.get(x.get(W + 'char').lower(), '?'))
            else:
                walk(x)
    walk(node)
    return ''.join(out)


def word_section(xml, first, last):
    on, parts = False, []
    for el in ET.parse(xml).getroot()[0]:
        text = text_of(el).strip()
        style = el.find(W + 'pPr/' + W + 'pStyle')
        if el.tag == W + 'p' and ((style is not None and style.get(W + 'val').startswith('Heading'))
                                  or text.startswith('3.4')):
            if re.match(re.escape(first) + r'(?![\d.])', text):
                on, text = True, text.removeprefix(first) if first[0].isdigit() else text
            elif re.match(re.escape(last) + r'(?![\d.])', text):
                on = False
        if not on:
            continue
        for p in el.iter(W + 'p') if el.tag == W + 'tbl' else [None]:
            t = text if p is None else text_of(p)
            if t.strip() not in TITLES:
                parts.append(t)
        for box in list(el.iter(W + 'txbxContent'))[:1]:
            parts += [text_of(p) for p in box.iter(W + 'p')]
    return '\n'.join(parts)


def words(text):
    text = re.sub(REFS, ' ', text.replace('\u200b', '').replace('\xa0', ' ').replace('−', '-'))
    return collections.Counter(re.findall(r'[^\W_]+|[≠<>=†]', text))


def main():
    repo, xml, first, last, section = sys.argv[1:]
    repo = pathlib.Path(repo).resolve()
    rel = '/' + str(pathlib.Path(section).resolve().relative_to(repo))
    with tempfile.TemporaryDirectory() as tmp:
        pdf = tmp + '/s.pdf'
        subprocess.run(['typst', 'compile', '--ignore-system-fonts', '--root', repo, '--input', 'draft=1',
                        '--input', 'section=' + rel, pathlib.Path(__file__).with_name('single.typ'), pdf], check=True)
        new = subprocess.run(['pdftotext', pdf, '-'], check=True, capture_output=True, text=True).stdout
    a, b = words(word_section(xml, first, last)), words(new)
    print(f'{sum(a.values())} words in Word, {sum(b.values())} in Typst')
    print('missing:', dict(a - b))
    print('added:  ', dict(b - a))
    sys.exit(bool(a - b or b - a))


main()
