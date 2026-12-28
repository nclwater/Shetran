"""Turn the Word manual into draft Typst files, one per section.

Usage: python3 -I extract.py <unzipped docx>/word/document.xml <output folder>

Every row of an input-format table becomes a record() call, or one row() of it.
Word lines up variable names and descriptions only by line wrapping, so names are
matched to descriptions by comparing line counts; doubtful rows get a CHECK comment.
Mentions of input lines, tables and figures become references. Standard library only.
"""
import math
import pathlib
import re
import sys
import xml.etree.ElementTree as ET

W = '{http://schemas.openxmlformats.org/wordprocessingml/2006/main}'
CODE = r'(?:FR|ET|OC|VS|SM|BK|SY|CM|MNFC|MNFN|MNP|MN|ME|PR|EP|BC)\d+[a-z]?'
CODE_CELL = re.compile(rf'^(:?){CODE}(:?)$')
SYMBOL = {'f0b9': '≠', 'f061': 'α', 'f072': 'ρ'}
CAPTIONS = {
    'Table 1.1': 'tab-array-sizes', 'Table 1.2': 'tab-file-units', 'Table 2.1': 'tab-flow-codes',
    'Table 2.2': 'tab-boundary-files', 'Table 2.3': 'tab-plan-characters', 'Table 2.4': 'tab-plan-lines',
    'Table 2.5': 'tab-plan-properties', 'Table 3.1': 'tab-constants', 'Table 3.2': 'tab-dimensions',
    'Figure 1.1': 'fig-rundata-dialog', 'Figure 2.1': 'fig-grid-size', 'Figure 2.2': 'fig-plan-example',
    'Figure 2.3': 'fig-output-items', 'Figure 3.1': 'fig-catchment-map', 'Figure 3.2': 'fig-element-numbers',
    'Figure 3.3': 'fig-number-properties', 'Figure 3.4': 'fig-number-attributes', 'Figure 3.5': 'fig-psi-datasets',
    'Figure 3.6': 'fig-psi-line-plot', 'Figure 3.7': 'fig-theta-image',
}
LINE_WIDTH = 57  # characters per line in the Word description column


def runs(par):
    """[(text, style set)] of a paragraph; text boxes and drawings are skipped."""
    out = []
    def walk(node):
        for r in node:
            if r.tag == W + 'r':
                pr = r.find(W + 'rPr')
                style = set()
                if pr is not None:
                    for tag, name in (('b', 'b'), ('i', 'i')):
                        e = pr.find(W + tag)
                        if e is not None and e.get(W + 'val', '1') not in ('0', 'false'):
                            style.add(name)
                    v = pr.find(W + 'vertAlign')
                    if v is not None and v.get(W + 'val') in ('subscript', 'superscript'):
                        style.add(v.get(W + 'val')[:3])
                    f = pr.find(W + 'rFonts')
                    if f is not None and 'Courier' in (f.get(W + 'ascii') or ''):
                        style.add('code')
                for x in r:
                    if x.tag == W + 't':
                        out.append((x.text or '', frozenset(style)))
                    elif x.tag == W + 'tab':
                        out.append(('\t', frozenset(style)))
                    elif x.tag == W + 'br' and x.get(W + 'type') is None:
                        out.append(('\n', frozenset(style)))
                    elif x.tag == W + 'sym':
                        out.append((SYMBOL.get(x.get(W + 'char').lower(), '??SYM??'), frozenset(style)))
            elif r.tag in (W + 'hyperlink', W + 'smartTag', W + 'ins', W + 'sdt', W + 'sdtContent'):
                walk(r)
    walk(par)
    merged = []
    for t, s in out:
        if merged and merged[-1][1] == s:
            merged[-1] = (merged[-1][0] + t, s)
        elif merged and not t.strip():
            merged[-1] = (merged[-1][0] + t, merged[-1][1])
        else:
            merged.append((t, s))
    return merged


def plain(par):
    return ''.join(t for t, _ in runs(par)).strip()


def escape(text):
    text = re.sub(r'([\\#$*_`@<>~\[\]])', r'\\\1', text)
    text = text.replace('--', r'\-\-').replace('//', r'\/\/').replace('...', r'\...')
    def ref(m):
        end = ';' if re.match(r'[(\[;]|\.[A-Za-z]', text[m.end():].replace('\\', '', 1)) else ''
        return f'#line-ref("{m[0]}"){end}'
    text = re.sub(rf'\b{CODE}\b', ref, text)
    def cap(m):
        key = ('Table ' if m[1].lower().startswith('t') else 'Figure ') + m[2]
        return '@' + CAPTIONS[key] if key in CAPTIONS else m[0]
    text = re.sub(r'\bAppendix A\b', '@app-data-formats', text)
    text = re.sub(r'\bAppendix B\b', '@app-sediment-concentration', text)
    return re.sub(r'\b(Tables?|Figures?|Fig\.?)\s+(\d\.\d)\b', cap, text, flags=re.I)


def inline(par):
    out = ''
    for text, style in runs(par):
        core = re.sub(r'[ \u00a0]+', ' ', text).replace('\t', ' ')
        lead, body, tail = re.match(r'^(\s*)(.*?)(\s*)$', core, re.S).groups()
        if not body:
            out += lead
            continue
        s = escape(body)
        if 'sub' in style:
            s = f'#sub[{s}]'
        elif 'sup' in style:
            s = f'#super[{s}]'
        if 'i' in style:
            s = f'#emph[{s}]'
        if 'b' in style:
            s = f'#strong[{s}]'
        out += lead + s + tail
    out = re.sub(r'[ \t]+', ' ', out).strip()
    return re.sub(r'^([=+\-/]|\d+\.)(?=\s|$)', r'\\\1', out)


def lines(text):
    return max(1, math.ceil(len(text) / LINE_WIDTH))


def pair(names, descs):
    """Match descriptions to names in order. names: [(name, line slots)], first may be ''."""
    n, m = len(names), len(descs)
    inf = 10 ** 9
    best = [[(inf, None)] * (m + 1) for _ in range(n + 1)]
    best[0][0] = (0, None)
    for i in range(1, n + 1):
        for j in range(m + 1):
            for k in range(j + 1):
                if best[i - 1][k][0] == inf:
                    continue
                used = sum(lines(d) for d in descs[k:j])
                cost = abs(used - names[i - 1][1]) + (4 if k == j and names[i - 1][0] else 0)
                if best[i - 1][k][0] + cost < best[i][j][0]:
                    best[i][j] = (best[i - 1][k][0] + cost, k)
    cost, groups, j = best[n][m][0], [], m
    for i in range(n, 0, -1):
        k = best[i][j][1]
        groups.append((k, j))
        j = k
    return cost, groups[::-1]


def cell(tc):
    return tc.findall(W + 'p')


def joined(pars, sep=' '):
    return sep.join(x for x in (inline(p) for p in pars) if x)


def name_key(name, par):
    """A variable name as dictionary key, or as content if it has subscripts or symbols."""
    if any(s & {'sub', 'sup'} for _, s in runs(par)) or not name.isascii():
        return None, inline(par)
    return (name if re.fullmatch(r'[A-Za-z][A-Za-z0-9_-]*', name) else f'"{name}"'), name


def record(rows):
    """All table rows of one input line as Typst source. rows: [(cells, code, cols)]"""
    code = rows[0][1]
    if not code:
        return ''.join('#record(none, ' + row(*r) + '\n' for r in rows)
    if len(rows) == 1:
        return (f'#record("{code}", ' + row(*rows[0]) + '\n').replace('", )[', '")[')
    return f'#record("{code}",\n' + ''.join('  row(' + row(*r) + ',\n' for r in rows) + ')\n'


def row(tcs, code, cols):
    """One table row as Typst source. cols: repeat, only-if and notes, already converted."""
    fmt_pars, desc_pars = cell(tcs[1]), cell(tcs[2])
    left = [plain(p) for p in fmt_pars]
    pars = {plain(p): p for p in fmt_pars}
    fmt = ''
    while left and (not fmt and (re.match(r'^[(*]', left[0]) or re.match(r'^(I|F|L|FA|FC|FG|IG|C\d*)$', left[0]))
                    or fmt.count('(') > fmt.count(')')):
        fmt += left.pop(0)
    descs = [p for p in desc_pars if plain(p)]
    names = []
    for x in left:
        if x:
            names.append([x, 1])
        elif names:
            names[-1][1] += 1
        else:
            names.append(['', 1])
    check, items, rows = '', '', []
    if descs:
        if names:
            items, rest = inline(descs[0]), descs[1:]
            texts = [plain(p) for p in rest]
            cost, groups = pair(names, texts)
            extra = sum(1 for n, _ in names if n) != len(rest)
            if cost > 1 or extra:
                check = f'  // CHECK (cost {cost}): names {left} | descriptions {[t[:40] for t in texts]}\n'
            for (name, _), (a, b) in zip(names, groups):
                body = ' \\\n      '.join(inline(p) for p in rest[a:b])
                if name:
                    rows.append((*name_key(name, pars[name]), body))
                elif body:
                    items += ' \\\n    ' + body
        else:
            items = ' \\\n    '.join(inline(p) for p in descs)
    args = []
    sediment = len(tcs) == 5
    if fmt:
        args.append(f'format: "{fmt}"')
    for key, val in zip(('variable', 'only-if') if sediment else ('repeat', 'only-if', 'notes'), cols):
        if val or key == 'variable':
            args.append(f'{key}: [{val}]')
    s = ', '.join(args)
    if rows:
        s += (',' if args else '') + '\n' + check + '  vars: (\n'
        if any(key is None for key, _, _ in rows):
            s += ''.join(f'    ({"`" + n + "`" if key else "[" + n + "]"}, [{d}]),\n' for key, n, d in rows)
        else:
            s += ''.join(f'    {key}: [{d}],\n' for key, _, d in rows)
        s += '  )'
    return s + f')[{items}]'


def group(rows):
    """Rows without a code belong to the last row that has one."""
    groups = []
    for r in rows:
        if r[1] or not groups:
            groups.append([r])
        else:
            groups[-1].append(r)
    return groups


def table(tbl):
    rows = tbl.findall(W + 'tr')
    ncol = max(len(r.findall(W + 'tc')) for r in rows)
    first = [plain(p) for p in cell(rows[0].findall(W + 'tc')[0])]
    is_record = ncol >= 5 and all(not x or CODE_CELL.match(x) or x == 'Code' for x in first)
    out = []
    if is_record:
        kept = []
        for r in rows:
            tcs = r.findall(W + 'tc')
            if len(tcs) == 7 and not any(plain(p) for p in cell(tcs[6])):
                tcs = tcs[:6]
            texts = [' '.join(plain(p) for p in cell(c)).strip() for c in tcs]
            if texts[0] == 'Code' or not any(texts):
                continue
            m = CODE_CELL.match(texts[0])
            if texts[0] and not m or len(tcs) not in (5, 6):
                out.append(f'// CHECK row with {len(tcs)} cells: {texts}\n')
            cols = [joined(cell(c), ' \\ ' if i == 2 else ' ') for i, c in enumerate(tcs[3:6])]
            if kept and len(cols) == 3:  # Word splits some conditions and notes over two rows
                prev = kept[-1][2]
                if cols[1].startswith('(#line-ref') and prev[1] and '#line-ref' not in prev[1]:
                    prev[1], cols[1] = prev[1] + ' ' + cols[1], ''
                if cols[2] and prev[2] and not re.search(r'[.!?)\]]$', prev[2]):
                    prev[2], cols[2] = prev[2] + ' ' + cols[2], ''
            kept.append((tcs, texts[0].rstrip(':') if m else '', cols))
        return ''.join(out) + ''.join(record(g) for g in group(kept))
    out.append(f'#table(columns: {ncol},\n')
    for r in rows:
        out.append('  ' + ', '.join(f'[{joined(cell(c), chr(10) + "    " + chr(92) + " ")}]' for c in r.findall(W + 'tc')) + ',\n')
    return ''.join(out) + ')\n'


def main():
    body = ET.parse(sys.argv[1]).getroot()[0]
    out = pathlib.Path(sys.argv[2])
    out.mkdir(parents=True, exist_ok=True)
    n, buf, name, started = 0, [], '', False
    def flush():
        if buf:
            (out / f'{n:02d}-{name}.typ').write_text('\n'.join(buf) + '\n')
    for el in body:
        if el.tag == W + 'p':
            st = el.find(W + 'pPr/' + W + 'pStyle')
            st = st.get(W + 'val') if st is not None else ''
            text = plain(el)
            if re.match(r'Heading[1236]', st):
                title = re.sub(r'^\d+(\.\d+)*\s*', '', text)
                if st == 'Heading1':
                    started = True
                if not started or not title:
                    continue
                level = {'1': 1, '2': 2, '3': 3, '6': 3}[st[-1]]
                if level <= 2 or (st == 'Heading3' and re.match(r'2\.(5|1[02])\.', text)):
                    flush()
                    n, buf[:] = n + 1, []
                    name = re.sub(r'[^a-z0-9]+', '-', title.lower()).strip('-')[:40]
                buf.append('=' * level + ' ' + escape(title) + '\n')
                continue
            if not started:
                continue
            for box in list(el.iter(W + 'txbxContent'))[:1]:
                buf.append('// TEXT BOX\n```\n' + '\n'.join(
                    ''.join(t for t, _ in runs(p)).replace('\xa0', ' ') for p in box.iter(W + 'p')) + '\n```\n')
            if any(True for _ in el.iter(W + 'drawing')) and not list(el.iter(W + 'txbxContent')):
                buf.append('// IMAGE\n')
            if text:
                mark = {'Figure': '// CAPTION ', 'Table': '// CAPTION '}.get(st, '')
                if el.find(W + 'pPr/' + W + 'numPr') is not None:
                    mark = '- '
                if re.match(r'(START|END|Start|End) of (LOOP|Loop|CHANNEL)', text, re.I) and mark == '':
                    text = inline(el)
                    buf.append(f'#loop-{"end" if text.upper().startswith("END") else "start"}[{text}]\n')
                    continue
                buf.append(mark + inline(el) + '\n')
        elif el.tag == W + 'tbl' and started:
            s = table(el)
            if s:
                buf.append(s)
    flush()


main()
