"""Convert UT Austin Dharmaśāstra Google-Docs exports to SARIT-style TEI."""
import sys, re, json, os, unicodedata, datetime
from xml.sax.saxutils import escape, quoteattr
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import gparse

D = '/tmp/claude-1000/s/327272727746/scratchpad/dl/'
TODAY = '2026-12-16'
COLNAME = {'ff0000': 'red', 'ee0000': 'red', 'ff2600': 'red', 'ff1c1c': 'red', '0096ff': 'blue', '0066ff': 'blue', '3366ff': 'blue', '002060': 'darkblue', '0000ff': 'blue', '00b050': 'green', '00b0f0': 'blue', '006600': 'green',
           '9900ff': 'purple', 'ff00ff': 'magenta', '0070c0': 'blue', 'c00000': 'darkred', '38761d': 'green',
           'ff9900': 'orange', '980000': 'darkred', '1155cc': 'blue', '0b5394': 'blue', '4a86e8': 'blue',
           '00ff00': 'green', '674ea7': 'purple', '7030a0': 'purple', 'e69138': 'orange', '0000cc': 'blue',
           'cc0000': 'red', '00b0ff': 'lightblue', '274e13': 'green', '6aa84f': 'green', '3c78d8': 'blue',
           'a61c00': 'darkred', '351c75': 'purple', '1c4587': 'blue', '2e74b5': 'blue', 'e06666': 'red',
           'f1c232': 'yellow', 'ffff00': 'yellow', '00ffff': 'cyan', 'ff0066': 'red', '0563c1': 'blue'}
IGNORE_COL = {'000000', '464646', '434343', '222222', '333333', '1f1f1f', '111111', '202124', '666666', '444444', '212121', '0d0d0d', '1a1a1a', '202122', '3c4043', '5f6368'}
VOW = re.compile(r'ai|au|[aāiīuūṛṝḷḹeo]', re.I)
DTAIL = re.compile(r'\|\s*(?:\(?[\d.,\-–; ]*\)?)?\s*(?:\|\|?)?\s*(?:iti\s*\|+)?\s*(?:[\[(][^\])]{0,60}[\])])?\s*(?:\|+)?\s*$')
DDOUBLE = re.compile(r'(\|\||॥)\s*(?:\(?[\d.,\-–; ]*\)?)?\s*(?:\|\|)?\s*(?:iti\s*\|*)?\s*(?:[\[(][^\])]{0,60}[\])])?\s*(?:\|+)?\s*$')
VNUM = re.compile(r'\|\|\s*\(?\s*(\d+(?:\s*[.\-–]\s*\d+)*)\s*\)?\s*(?:\|\|)?\s*$')
TRAILER = re.compile(r'^[\s|\[\(]*(iti|samāpt)', re.I)
INVOC = re.compile(r'nama[ḥs]|namo |jayat|^\s*oṃ\b|hariḥ', re.I)
HEADWORD = re.compile(r"(dhyāyaḥ|prakaraṇam|kāṇḍ[aā]\w*|sargaḥ|paṭalaḥ|praśnaḥ|khaṇḍaḥ|paricchedaḥ|^\[?Chapter \w+)\s*\|*\s*\]?\s*$", re.I)

PB = re.compile(r'^\s*\[(?:p\.\s*)?(\d+)\](\s{2,}|\s*$)')
def dn(t): return t.replace('॥', '||').replace('।', '|').replace('//', '||').replace(' /', ' |')
IAST_MAP = [(re.compile('r[\u0325][\u0304]|r[\u0304][\u0325]'), 'ṝ'), (re.compile('R[\u0325][\u0304]|R[\u0304][\u0325]'), 'Ṝ'),
            (re.compile('l[\u0325][\u0304]'), 'ḹ'), (re.compile('L[\u0325][\u0304]'), 'Ḹ'),
            (re.compile('r[\u0325]'), 'ṛ'), (re.compile('R[\u0325]'), 'Ṛ'), (re.compile('l[\u0325]'), 'ḷ'), (re.compile('L[\u0325]'), 'Ḷ'),
            (re.compile('ṁ'), 'ṃ'), (re.compile('Ṁ'), 'Ṃ'), (re.compile('ē'), 'e'), (re.compile('Ē'), 'E'), (re.compile('ō'), 'o'), (re.compile('Ō'), 'O')]
def iast(s):
    for p, r in IAST_MAP: s = p.sub(r, s)
    return s
def nfc(s): return iast(unicodedata.normalize('NFC', s))
def syll(s): return len(VOW.findall(s))

class Blk:
    """wrapper with derived properties"""
    def __init__(s, b, blank_before):
        s.b = b; s.kind = b.kind; s.blank = blank_before; s.pb = None
        raw = ''.join(t for t, f in b.runs if t != '\x00FN')
        m = PB.match(raw) if b.kind == 'p' else None
        if m:
            s.pb = m.group(1); k = m.end(); nr = []
            for t, f in b.runs:
                if t == '\x00FN' or k <= 0: nr.append((t, f)); continue
                if len(t) <= k: k -= len(t); continue
                nr.append((t[k:], f)); k = 0
            b.runs = nr
            raw = ''.join(t for t, f in b.runs if t != '\x00FN')
        s.raw = raw
        s.text = raw.strip(); s.dt = dn(s.text)
        lead = len(raw) - len(raw.lstrip(' \t'))
        s.tabs = (lead // 6) if lead >= 2 else 0
        s.indent = b.indent
        s.center = b.align == 'center'
        txtruns = [(t, f) for t, f in b.runs if t != '\x00FN' and t.strip()]
        s.allbold = bool(txtruns) and all('bold' in f for t, f in txtruns)
        s.allital = bool(txtruns) and all('italic' in f for t, f in txtruns)

def unwrap(href):
    m = re.match(r'https://www\.google\.com/url\?q=([^&]+)', href)
    if m:
        import urllib.parse
        return urllib.parse.unquote(m.group(1))
    return href

class Conv:
    def __init__(s, docid, legend=None, mode='normal', sutra=False):
        s.mode = mode; s.sutra = sutra
        s.docid = docid
        s.blocks, s.fns = gparse.parse(D + f'html/{docid}.html')
        s.fn_n = 0
        s.stats = dict(lg=0, l=0, p=0, head=0, trailer=0, div=0, note=0, table=0, ab=0)
        s.colours = {}
        s.unused_fn = set(s.fns)
        s.split()
        ft = ' '.join(b.text for b in s.front)
        s.leg_mula = bool(re.search(r'm[ūu]la[^.]{0,40}\bBOLD', ft, re.I | re.S))
        s.leg_red = bool(re.search(r'Names of authors and texts:\s*RED', ft, re.I))
        s.leg_blue = bool(re.search(r'(Citations from other texts[^:]*|Texts cite[sd]?|Prose \w+ cited):\s*BLUE', ft, re.I))
        if legend: s.leg_mula, s.leg_red, s.leg_blue = legend

    # ---- splitting cover / front / body
    def split(s):
        bl = []
        blank = False
        for b in s.blocks:
            if b.kind in ('p', 'li', 'h1', 'h2', 'h3', 'h4', 'h5', 'h6'):
                if not PB.match(''.join(t for t, f in b.runs if t != '\x00FN')) and not ''.join(t for t, f in b.runs if t != '\x00FN').strip() and not any(t == '\x00FN' for t, f in b.runs):
                    blank = True; continue
            bl.append(Blk(b, blank)); blank = False
        hrs = [i for i, b in enumerate(bl) if b.kind == 'hr']
        first = hrs[0] if hrs and hrs[0] < 40 else -1
        s.cover = bl[:first] if first >= 0 else []
        rest = bl[first + 1:]
        # front ends at last hr within the first 90 non-blank blocks of rest
        cut = 0
        ov = BODY_START.get(s.docid)
        if ov is not None:
            for i, b in enumerate(rest):
                if b.text.startswith(ov): cut = i; break
            else: raise SystemExit(f'override not found {s.docid} {ov}')
        else:
            for i, b in enumerate(rest[:90]):
                if b.kind == 'hr': cut = i + 1
        if s.mode != 'normal': cut = len(rest)
        tail = []
        ui = [i for i, b in enumerate(s.cover) if re.match(r'(University of|Kyoto University)', b.text)]
        if ui: tail = s.cover[ui[-1] + 1:]; s.cover = s.cover[:ui[-1] + 1]
        s.front = tail + [b for b in rest[:cut] if b.kind != 'hr']
        s.body = rest[cut:]
        ct = '\n'.join(b.text for b in s.cover)
        m = re.search(r'Searchable Electronic Edition.*?(?:License|Licence)\.?', ct, re.S)
        s.licence = re.sub(r'\s+', ' ', m.group(0)) if m else ''
        m = re.search(r'Last updated:?\s*([^\n]+)', ct)
        s.updated = m.group(1).strip() if m else ''
        s.covertext = ct

    # ---- inline
    def inline(s, runs, drop=(), strip=True):
        """runs -> xml string. drop: fmt tokens handled at element level"""
        # merge
        merged = []
        for t, f in runs:
            if t == '\x00FN': merged.append((t, f)); continue
            f = tuple(x for x in f if x not in drop)
            if merged and merged[-1][0] != '\x00FN' and merged[-1][1] == f:
                merged[-1] = (merged[-1][0] + t, f)
            else: merged.append((t, f))
        # whitespace-only runs lose formatting
        merged = [(t, () if (t != '\x00FN' and not t.strip()) else f) for t, f in merged]
        m2 = []
        for t, f in merged:
            if m2 and t != '\x00FN' and m2[-1][0] != '\x00FN' and m2[-1][1] == f: m2[-1] = (m2[-1][0] + t, f)
            else: m2.append((t, f))
        out = []
        for t, f in m2:
            if t == '\x00FN':
                out.append(s.note(f)); continue
            t = nfc(t)
            parts = t.split('\n')
            x = '<lb/>'.join(escape(re.sub(r'[ \t\r\f\v]+', ' ', p)) for p in parts)
            rend = []; wrap = []
            for tok in f:
                if tok.startswith('color:'):
                    c = tok[6:]
                    if c in IGNORE_COL: continue
                    name = COLNAME.get(c, 'color(' + c + ')')
                    s.colours[name] = s.colours.get(name, 0) + 1
                    if name == 'red' and s.leg_red: wrap.append(('name', ' rend="red"'))
                    elif name == 'blue' and s.leg_blue: wrap.append(('quote', ' rend="blue"'))
                    else: rend.append(name)
                elif tok.startswith('bg:'):
                    rend.append('background(' + tok[3:] + ')')
                elif tok.startswith('href:'):
                    h = unwrap(tok[5:])
                    if h.startswith('#'): continue
                    wrap.append(('ref', ' target=' + quoteattr(h)))
                else: rend.append(tok)
            if any(w[0] == 'ref' for w in wrap):
                rend = [r for r in rend if r not in ('underline', 'blue')]
                wrap = [w for w in wrap if w[0] == 'ref']
            if rend:
                order = ['bold', 'italic', 'underline', 'strikethrough', 'sup', 'sub']
                rend.sort(key=lambda r: order.index(r) if r in order else 99)
                x = f'<hi rend="{" ".join(rend)}">{x}</hi>'
            for tag, att in wrap:
                x = f'<{tag}{att}>{x}</{tag}>'
            out.append(x)
        r = ''.join(out)
        for _ in range(3):
            r = re.sub(r'( +)((?:</(?:hi|name|quote|ref)>)+)', r'\2\1', r)
            r = re.sub(r'((?:<(?:hi|name|quote|ref)\b[^>]*>)+)( +)', r'\2\1', r)
        r = re.sub(r'<(hi|name|quote)\b[^>]*></\1>', '', r)
        if strip:
            r = re.sub(r'^(\s|<lb/>)+', '', r); r = re.sub(r'(\s|<lb/>)+$', '', r)
            # leading/trailing space inside first/last element
            r = re.sub(r'^((?:<[^/][^>]*>)+)\s+', r'\1', r)
            r = re.sub(r'\s+((?:</[^>]+>)+)$', r'\1', r)
        return r

    def note(s, fid):
        s.fn_n += 1; s.stats['note'] += 1
        s.unused_fn.discard(fid)
        bl = [b for b in s.fns.get(fid, []) if ''.join(t for t, f in b.runs if t != '\x00FN').strip()]
        if not bl: return f'<note place="foot" n="{s.fn_n}"/>'
        if len(bl) == 1:
            return f'<note place="foot" n="{s.fn_n}">{s.inline(bl[0].runs)}</note>'
        return f'<note place="foot" n="{s.fn_n}">' + ''.join(f'<p>{s.inline(b.runs)}</p>' for b in bl) + '</note>'

    # ---- block-level
    def para(s, b, lang_front=False):
        rend = []
        drop = []
        if b.center: rend.append('center')
        elif b.tabs or b.indent >= 30: rend.append('indent')
        if b.allbold: rend.append('bold'); drop.append('bold')
        if b.allital: rend.append('italic'); drop.append('italic')
        x = s.inline(b.b.runs, drop=tuple(drop))
        if not lang_front and s.leg_mula and b.allbold and not b.center:
            s.stats['ab'] += 1
            if s.sutra: return f'<ab type="sūtra" rend="{" ".join(rend)}">{x}</ab>'
            rend.remove('bold')
            a = f' rend="{" ".join(rend)}"' if rend else ''
            return f'<p{a}><quote type="base-text" rend="bold">{x}</quote></p>'
        s.stats['p'] += 1
        a = f' rend="{" ".join(rend)}"' if rend else ''
        return f'<p{a}>{x}</p>'

    def table(s, b, front=False):
        s.stats['table'] += 1
        rows = []
        for r in b.b.rows:
            cells = []
            for c in r:
                inner = s.flow([x for x in s.wrap(c)], front=front, divs=False)
                cells.append('<cell>' + ''.join(inner) + '</cell>')
            rows.append('<row>' + ''.join(cells) + '</row>')
        return '<table>' + '\n'.join(rows) + '</table>'

    def wrap(s, raw):
        out = []; blank = False
        for b in raw:
            if b.kind != 'table' and b.kind != 'hr' and not ''.join(t for t, f in b.runs if t != '\x00FN').strip() and not any(t == '\x00FN' for t, f in b.runs):
                blank = True; continue
            out.append(Blk(b, blank)); blank = False
        return out

    def is_head(s, b):
        if b.kind in ('h1', 'h2', 'h3', 'h4', 'h5', 'h6'): return True
        if len(b.text) > 200: return False
        if b.center: return True
        if b.allbold and not b.tabs and len(b.text) < 90 and HEADWORD.search(b.dt) and '||' not in b.dt.strip('| '): return True
        return False

    def verse_cand(s, b):
        if b.kind != 'p' or b.center or len(b.text) > 150 or not b.text: return None
        if any(t == '\n' for t, f in b.b.runs): return None
        if b.tabs or b.indent >= 30: return 'ind'
        if DTAIL.search(b.dt) and 12 <= syll(b.dt.split('|')[0]) <= 26: return 'flat'
        return None

    def lg(s, chunk):
        last = chunk[-1].dt
        m = VNUM.search(last)
        n = re.sub(r'\s+', '', m.group(1)) if m else None
        allbold = all(b.allbold for b in chunk)
        ls = []
        for b in chunk:
            drop = ('bold',) if allbold else ()
            a = ' rend="indent"' if b.tabs >= 2 else ''
            ls.append(f'<l{a}>{s.inline(b.b.runs, drop=drop)}</l>')
            s.stats['l'] += 1
        s.stats['lg'] += 1
        att = ''
        if allbold:
            att += ' type="mūla" rend="bold"' if s.leg_mula else ' rend="bold"'
        if n: att += f' n="{n}"'
        return f'<lg{att}>' + ''.join(ls) + '</lg>'

    def verse_ok(s, chunk, kinds):
        last = chunk[-1].dt
        if not DTAIL.search(last): return False
        if 'flat' in kinds:
            if not (2 <= len(chunk) <= 3) or not DDOUBLE.search(last): return False
            for b in chunk[:-1]:
                if DDOUBLE.search(b.dt) or not DTAIL.search(b.dt): return False
            return True
        if len(chunk) == 1:
            if s.sutra and chunk[0].allbold: return False
            t = chunk[0].dt
            core = re.sub(r'[\[(][^\])]*[\])]', '', t)
            halves = [h for h in re.split(r'\|+', core) if syll(h) >= 5]
            if len(halves) == 1 and 15 <= syll(halves[0]) <= 17: return True
            if len(halves) == 2 and all(15 <= syll(h) <= 17 for h in halves): return True
            return False
        if len(chunk) > 8: return False
        if DDOUBLE.search(last): return True
        sy = [syll(re.sub(r'[\[(][^\])]*[\])]', '', b.dt).split('|')[0]) for b in chunk]
        if all(15 <= x <= 17 for x in sy): return True
        return min(sy) >= 11 and max(sy) <= 24 and max(sy) - min(sy) <= 1

    def flow(s, bl, front=False, divs=True):
        """returns list of xml strings; with divs=True returns list of ('head'|'trailer'|'item', xml)"""
        out = []
        i = 0
        def emit(kind, x): out.append((kind, x) if divs else x)
        while i < len(bl):
            b = bl[i]
            if b.kind == 'hr': i += 1; continue
            if b.pb is not None:
                if divs: out.append(('pb', f'<pb n="{b.pb}"/>'))
                else: out.append(f'<pb n="{b.pb}"/>')
                s.stats['pb'] = s.stats.get('pb', 0) + 1
                if not b.text: i += 1; continue
            if b.kind == 'table': emit('item', s.table(b, front)); i += 1; continue
            if b.kind == 'li':
                items = []
                while i < len(bl) and bl[i].kind == 'li':
                    items.append(f'<item>{s.inline(bl[i].b.runs)}</item>'); i += 1
                emit('item', '<list>' + ''.join(items) + '</list>'); continue
            if not front and divs and s.is_head(b):
                x = s.inline(b.b.runs, drop=('bold',) if b.allbold else ())
                if b.kind == 'p' and INVOC.search(b.text) and not HEADWORD.search(b.text) and not TRAILER.search(b.text):
                    emit('item', s.para(b))
                elif TRAILER.search(b.text):
                    emit('trailer', x)
                elif out and out[-1][0] == 'trailer' and not b.blank and not re.search(r'\|\s*[\d. ]*\|*\s*$', dn(bl[i-1].text)) and not re.match(r'\W*atha\b', b.text):
                    out[-1] = ('trailer', out[-1][1] + '<lb/>' + x)
                else:
                    emit('head', x)
                i += 1; continue
            if front and b.kind.startswith('h'):
                emit('item', f'<p rend="bold">{s.inline(b.b.runs, drop=("bold",))}</p>'); s.stats['p'] += 1; i += 1; continue
            if not front and b.kind == 'p' and any(t == '\n' for t, f in b.b.runs) and re.search(r'\|\|\s*\S{0,20}\s*$', b.dt) and len(b.text) < 400:
                lines = [[]]
                for t, f in b.b.runs:
                    if t == '\n': lines.append([])
                    else: lines[-1].append((t, f))
                lines = [l for l in lines if ''.join(t for t, f in l if t != '\x00FN').strip()]
                m = re.search(r'(?://|\|\|)\s*(\S*\d\S*)\s*$', b.text)
                att = f' n={quoteattr(m.group(1))}' if m else ''
                emit('item', f'<lg{att}>' + ''.join(f'<l>{s.inline(l)}</l>' for l in lines) + '</lg>')
                s.stats['lg'] += 1; s.stats['l'] += len(lines); i += 1; continue
            if not front:
                k = s.verse_cand(b)
                if k:
                    chunk = [b]; kinds = {k}; j = i + 1
                    while not DDOUBLE.search(chunk[-1].dt) and j < len(bl) and not bl[j].blank:
                        k2 = s.verse_cand(bl[j])
                        if not k2 or s.is_head(bl[j]): break
                        chunk.append(bl[j]); kinds.add(k2); j += 1
                        if len(chunk) > 8: break
                    if s.verse_ok(chunk, kinds):
                        emit('item', s.lg(chunk)); i = j; continue
            emit('item', s.para(b, lang_front=front)); i += 1
        return out

    def body_xml(s):
        items = s.flow(s.body)
        divs = []; cur = None; pending = []
        def new():
            d = dict(heads=list(pending), content=[], trailers=[], nh=0); pending.clear(); divs.append(d); return d
        for kind, x in items:
            if kind == 'pb':
                if cur is None or cur['trailers']: pending.append(x)
                elif not cur['content']: cur['heads'].append(x)
                else: cur['content'].append(x)
            elif kind == 'head':
                if cur is None or cur['content'] or cur['trailers']: cur = new()
                cur['heads'].append(f'<head>{x}</head>'); cur['nh'] += 1
            elif kind == 'trailer':
                if cur is None: cur = new()
                if cur['content']: cur['trailers'].append(x)
                else: cur['content'].append(f'<p rend="center">{x}</p>'); s.stats['p'] += 1
            else:
                if cur is None or cur['trailers']: cur = new()
                cur['content'].append(x)
        if pending:
            if not divs: new()
            else: divs[-1]['content' if not divs[-1]['trailers'] else 'trailers'].extend([] if divs[-1]['trailers'] else pending)
            if divs[-1]['trailers'] and pending: d = new(); d['content'] = d['heads']; d['heads'] = []
        out = []
        for d in divs:
            s.stats['div'] += 1; s.stats['head'] += d['nh']; s.stats['trailer'] += len(d['trailers'])
            out.append('<div>\n' + '\n'.join(d['heads']) + ('\n' if d['heads'] else '') + '\n'.join(d['content']) + ('\n' if d['content'] else '')
                       + ''.join(f'<trailer>{t}</trailer>\n' for t in d['trailers']) + '</div>')
        if s.unused_fn:
            out.append('<div type="notes">' + ''.join('<p>' + s.note(f) + '</p>' for f in sorted(s.unused_fn)) + '</div>')
        return '\n'.join(out)

    def front_xml(s):
        items = s.flow(s.front, front=True, divs=False)
        return '\n'.join(items)

BODY_START = {}
if os.path.exists(os.path.dirname(os.path.abspath(__file__)) + '/overrides.json'):
    BODY_START = json.load(open(os.path.dirname(os.path.abspath(__file__)) + '/overrides.json'))

if __name__ == '__main__':
    man = json.load(open(D + 'manifest.json'))
    for k, e in enumerate(man):
        if not os.path.exists(D + f"html/{e['id']}.html"): continue
        c = Conv(e['id'])
        bx = c.body_xml()
        fb = [b.text[:70] for b in c.body[:3]]
        print(k, e['label'][:30], '| front', len(c.front), '| leg', int(c.leg_mula), int(c.leg_red), int(c.leg_blue), '|', c.stats, c.colours, '| upd', c.updated, '| BODY:', fb)
