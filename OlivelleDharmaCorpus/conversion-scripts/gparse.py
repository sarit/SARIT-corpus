"""Parse a Google-Docs HTML export into a simple block list."""
import re, html
from html.parser import HTMLParser

def css_classes(h):
    m = re.search(r'<style[^>]*>(.*?)</style>', h, re.S)
    out = {}
    if not m: return out
    for c in re.finditer(r'\.(c\d+)\{([^}]*)\}', m.group(1)):
        d = dict(x.split(':', 1) for x in c.group(2).split(';') if ':' in x)
        out[c.group(1)] = d
    return out

def props_of(classes, css, style=''):
    d = {}
    for c in classes:
        d.update(css.get(c, {}))
    for x in style.split(';'):
        if ':' in x:
            k, v = x.split(':', 1); d[k.strip()] = v.strip()
    return d

def fmt_of(d):
    f = []
    if d.get('font-weight') in ('700', 'bold'): f.append('bold')
    if d.get('font-style') == 'italic': f.append('italic')
    if 'underline' in d.get('text-decoration', ''): f.append('underline')
    if 'line-through' in d.get('text-decoration', ''): f.append('strikethrough')
    va = d.get('vertical-align', '')
    if va == 'super': f.append('sup')
    if va == 'sub': f.append('sub')
    col = d.get('color', '').lower()
    if col and col not in ('#000000', 'inherit', '#000'): f.append('color:' + col.lstrip('#'))
    bg = d.get('background-color', '').lower()
    if bg and bg not in ('#ffffff', 'transparent', 'inherit'): f.append('bg:' + bg.lstrip('#'))
    return tuple(f)

class Block:
    __slots__ = ('kind', 'runs', 'align', 'indent', 'level', 'rows', 'fnid')
    def __init__(s, kind):
        s.kind = kind; s.runs = []; s.align = ''; s.indent = 0.0; s.level = 0; s.rows = None; s.fnid = None
    def text(s):
        return ''.join(r[0] for r in s.runs if r[0] not in ('\x00FN', ))
    def __repr__(s):
        return f'<{s.kind} {s.text()[:60]!r}>'

class P(HTMLParser):
    def __init__(s, css):
        super().__init__(convert_charrefs=True)
        s.css = css
        s.blocks = []          # top-level blocks
        s.footnotes = {}       # id -> list of blocks
        s.stack = [s.blocks]   # container stack
        s.cur = None
        s.fmt = []             # stack of span fmt
        s.href = []
        s.in_style = False
        s.table = []           # stack of tables under construction
        s.fn_div = None
        s.divdepth = 0
        s.fn_divdepth = None
    def cont(s): return s.stack[-1]
    def start_block(s, kind, attrs):
        a = dict(attrs)
        d = props_of((a.get('class') or '').split(), s.css, a.get('style') or '')
        b = Block(kind)
        b.align = d.get('text-align', '')
        def pt(x):
            m = re.match(r'(-?[\d.]+)pt', x or ''); return float(m.group(1)) if m else 0.0
        b.indent = pt(d.get('margin-left')) + pt(d.get('padding-left'))
        b.level = pt(d.get('text-indent'))
        s.cur = b
        s.cont().append(b)
        s.pfmt = fmt_of(d)
    def handle_starttag(s, tag, attrs):
        a = dict(attrs)
        if tag == 'style': s.in_style = True; return
        if tag == 'div':
            s.divdepth += 1; return
        if tag in ('p', 'h1', 'h2', 'h3', 'h4', 'h5', 'h6', 'li'):
            s.start_block(tag, attrs); return
        if tag == 'table':
            t = Block('table'); t.rows = []
            s.cont().append(t); s.table.append(t); s.cur = None; return
        if tag == 'tr' and s.table:
            s.table[-1].rows.append([]); return
        if tag in ('td', 'th') and s.table:
            cell = []
            s.table[-1].rows[-1].append(cell); s.stack.append(cell); s.cur = None; return
        if tag == 'span':
            d = props_of((a.get('class') or '').split(), s.css, a.get('style') or '')
            s.fmt.append(fmt_of(d)); return
        if tag == 'sup':
            s.fmt.append(('sup',)); return
        if tag == 'sub':
            s.fmt.append(('sub',)); return
        if tag == 'a':
            hid = a.get('id') or ''
            href = a.get('href') or ''
            if href.startswith('#ftnt') and not href.startswith('#ftnt_ref'):
                if s.cur is not None: s.cur.runs.append(('\x00FN', href[1:]))
                s.href.append('SKIP'); return
            if href.startswith('#ftnt_ref'):
                # start of a footnote body: the enclosing block belongs to footnote
                fid = href[1:].replace('ftnt_ref', 'ftnt')
                s.fn_div = fid
                s.fn_divdepth = s.divdepth
                lst = s.footnotes.setdefault(fid, [])
                # move current block from main to footnote
                if s.cur is not None and s.cont() and s.cont()[-1] is s.cur:
                    s.cont().pop(); lst.append(s.cur)
                s.stack.append(lst)
                s.href.append('SKIP'); return
            if href.startswith('#cmnt'):
                s.href.append('SKIP'); return
            s.href.append(href); return
        if tag == 'br':
            if s.cur is not None: s.cur.runs.append(('\n', ()))
            return
        if tag == 'hr':
            s.cont().append(Block('hr')); return
        if tag == 'img':
            return
    def handle_endtag(s, tag):
        if tag == 'style': s.in_style = False; return
        if tag == 'div':
            if s.fn_div is not None and s.divdepth == s.fn_divdepth:
                s.stack.pop(); s.fn_div = None
            s.divdepth -= 1; return
        if tag in ('p', 'h1', 'h2', 'h3', 'h4', 'h5', 'h6', 'li'):
            s.cur = None; return
        if tag == 'table' and s.table:
            s.table.pop(); return
        if tag in ('td', 'th') and s.table:
            s.stack.pop(); s.cur = None; return
        if tag in ('span', 'sup', 'sub'):
            if s.fmt: s.fmt.pop()
            return
        if tag == 'a':
            if s.href: s.href.pop()
            return
    def handle_data(s, data):
        if s.in_style or s.cur is None: return
        if s.href and s.href[-1] == 'SKIP': return
        f = set(s.pfmt)
        for x in s.fmt: f.update(x)
        # resolve conflicting colours: innermost wins
        cols = [y for x in s.fmt for y in x if y.startswith('color:')]
        f = {y for y in f if not y.startswith('color:')}
        if cols: f.add(cols[-1])
        elif any(y.startswith('color:') for y in s.pfmt): f.update(y for y in s.pfmt if y.startswith('color:'))
        if s.href and s.href[-1] not in ('SKIP', ''):
            f.add('href:' + s.href[-1])
        s.cur.runs.append((data.replace('\xa0', ' '), tuple(sorted(f))))

def parse(path):
    h = open(path, encoding='utf-8').read()
    css = css_classes(h)
    p = P(css); p.feed(h); p.close()
    return p.blocks, p.footnotes
