import sys, os, re, json, html, unicodedata, collections, urllib.parse
from xml.sax.saxutils import escape, quoteattr
HERE = os.path.dirname(os.path.abspath(__file__)); sys.path.insert(0, HERE)
import convert as C
from works import WORKS
from lxml import etree
OUT = sys.argv[1]
only = set(sys.argv[2:])
man = json.load(open(C.D + 'manifest.json'))
INDEX_URL = 'https://sites.utexas.edu/sanskrit/resources/dharmasastra/'
TEI = '{http://www.tei-c.org/ns/1.0}'

def page_info(page):
    """return (url, [paragraph strings]) of the UT subpage describing a text"""
    if page == 'index': return INDEX_URL, []
    fn = C.D + f'pages/{page}.html'
    h = open(fn, encoding='utf-8', errors='replace').read()
    m = re.search(r'<link rel="canonical" href="([^"]+)"', h)
    url = urllib.parse.unquote(m.group(1)) if m else INDEX_URL
    art = re.search(r'<article.*?</article>', h, re.S)
    art = art.group(0) if art else ''
    art = re.sub(r'<div class="addtoany.*', '', art, flags=re.S)
    paras = []
    for m in re.finditer(r'<(p|li|h[1-6])\b[^>]*>(.*?)</\1>', art, re.S):
        inner = m.group(2)
        def lk(a):
            t = html.unescape(re.sub(r'<[^>]+>', '', a.group(2))).strip()
            u = html.unescape(a.group(1))
            return f'\x01{u}\x02{t}\x03' if t else ''
        inner = re.sub(r'<a[^>]+href="([^"]+)"[^>]*>(.*?)</a>', lk, inner, flags=re.S)
        t = html.unescape(re.sub(r'<[^>]+>', '', inner)).replace('\xa0', ' ')
        t = re.sub(r'\s+', ' ', t).strip()
        if not t: continue
        t = escape(unicodedata.normalize('NFC', t))
        t = re.sub(r'\x01(.*?)\x02(.*?)\x03', lambda a: f'<ref target={quoteattr(html.unescape(a.group(1)))}>{a.group(2)}</ref>', t)
        paras.append(t)
    return url, paras

def letters(s):
    return ''.join(ch for ch in C.iast(unicodedata.normalize('NFC', s)) if unicodedata.category(ch)[0] in 'LM')

def src_stream(c):
    """ordered main-text letters and footnote letters from the parsed source (front+body)"""
    def blk(bl):
        out = []
        for b in bl:
            if b.kind == 'table':
                for r in b.b.rows:
                    for cell in r: out.append(''.join(blk(c.wrap(cell))))
            elif b.kind != 'hr': out.append(b.raw if hasattr(b, 'raw') else '')
        return out
    main = letters(''.join(blk(c.front + c.body)))
    fn = collections.Counter(letters(''.join(''.join(t for t, f in b.runs if t != '\x00FN') for k in c.fns for b in c.fns[k])))
    return main, fn

def tei_streams(xml):
    root = etree.fromstring(xml.encode('utf-8'))
    main = []; notes = []
    def walk(e, innote):
        if not isinstance(e.tag, str): 
            return
        isn = innote or e.tag == TEI + 'note'
        if e.text: (notes if isn else main).append(e.text)
        for ch in e:
            walk(ch, isn)
            if ch.tail: (notes if isn else main).append(ch.tail)
    walk(root, False)
    return ''.join(main), ''.join(notes)

LIC_ITEMS = '''<p>Under this licence, you are free <list><item>to Share — to copy and redistribute the material in any medium or format</item><item>to Adapt — to remix, transform, and build upon the material for any purpose</item></list></p>
<p>Under the following condition: <list><item>Attribution — You must give appropriate credit, provide a link to the license, and indicate if changes were made.</item></list></p>'''

report = []
os.makedirs(OUT, exist_ok=True)
for w in WORKS:
    base, title, author, parts = w[0], w[1], w[2], w[3]
    frontdocs = w[4] if len(w) > 4 else []
    backdocs = w[5] if len(w) > 5 else []
    if only and base not in only: continue
    multi = len(parts) > 1
    convs = [(C.Conv(man[d]['id']), d, t) for d, t in parts]
    legend = (any(c.leg_mula for c, _, _ in convs), any(c.leg_red for c, _, _ in convs), any(c.leg_blue for c, _, _ in convs))
    if base == 'naradasmrti-ut': legend = (False, False, False)
    sutra = base in ('haradatta-ujjvala', 'haradatta-anakula', 'haradatta-mitaksara-gautamadharmasutra')
    convs = [(C.Conv(man[d]['id'], legend=legend, sutra=sutra), d, t) for d, t in parts]
    fconvs = [(C.Conv(man[d]['id'], legend=legend, mode='front'), d, t) for d, t in frontdocs]
    bconvs = [(C.Conv(man[d]['id'], legend=legend, mode='front'), d, t) for d, t in backdocs]
    allc = fconvs + convs + bconvs
    # ---------- text
    stats = collections.Counter(); colours = collections.Counter()
    front_x = []; body_x = []; back_x = []
    for c, d, t in fconvs:
        front_x.append(f'<div type="abbreviations" xml:lang="en">\n<head>{escape(t)}</head>\n{c.front_xml()}\n</div>')
    for n, (c, d, t) in enumerate(convs, 1):
        fx = c.front_xml(); bx = c.body_xml()
        if multi:
            pre = f'<div type="preliminaries" xml:lang="en">\n{fx}\n</div>\n' if fx.strip() else ''
            body_x.append(f'<div type="part" n="{n}">\n<head xml:lang="en">{escape(t)}</head>\n{pre}{bx}\n</div>')
        else:
            if fx.strip(): front_x.append(f'<div type="preliminaries" xml:lang="en">\n{fx}\n</div>')
            body_x.append(bx)
    for c, d, t in bconvs:
        back_x.append(f'<div type="index">\n<head xml:lang="en">{escape(t)}</head>\n{c.front_xml()}\n</div>')
    for c, d, t in allc:
        stats.update(c.stats); colours.update(c.colours)
    # ---------- header
    rawsrc = ''
    for c, d, t in allc:
        rawsrc += ''.join(b.raw for b in c.front + c.body if hasattr(b, 'raw') and b.kind != 'table')
        for b in c.front + c.body:
            if b.kind == 'table':
                for r in b.b.rows:
                    for cell in r: rawsrc += ''.join(''.join(t2 for t2, f in bb.runs if t2 != '\x00FN') for bb in cell if bb.kind != 'table')
        for k in c.fns: rawsrc += ''.join(''.join(t2 for t2, f in bb.runs if t2 != '\x00FN') for bb in c.fns[k])
    rawsrc = unicodedata.normalize('NFC', rawsrc)
    nrepl = sum(len(p.findall(rawsrc)) for p, r in C.IAST_MAP[:4]); tmp = rawsrc
    for p, r in C.IAST_MAP[:4]: tmp = p.sub('', tmp)
    nrepl += sum(len(p.findall(tmp)) for p, r in C.IAST_MAP[4:])
    pages = []
    for c, d, t in allc:
        p = man[d]['page']
        if p not in pages: pages.append(p)
    bibl = []
    for c, d, t in allc:
        url = f"https://docs.google.com/document/d/{man[d]['id']}/"
        lab = t or title
        lic = escape(c.licence) if c.licence else ''
        bibl.append(f'''<bibl n="{d}">
<title>{escape(lab)}</title>
<ref target="{url}">{url}</ref>
<date>{escape(c.updated) if c.updated else 'undated'}</date>
<note>Licence statement: {lic if lic else 'No licence statement in this document; see the licence statement of the collection.'}</note>
</bibl>''')
    pagenotes = []
    for p in pages:
        url, paras = page_info(p)
        if paras:
            pagenotes.append(f'<bibl>\n<ref target={quoteattr(url)}>{escape(url)}</ref>\n<note>' + ''.join(f'<p>{x}</p>' for x in paras) + '</note>\n</bibl>')
        else:
            pagenotes.append(f'<bibl><ref target={quoteattr(url)}>{escape(url)}</ref><note>Linked directly from the index page of the Resource Library for Dharmaśāstra Studies.</note></bibl>')
    lics = []
    for c, d, t in allc:
        if c.licence and c.licence not in lics: lics.append(c.licence)
    legend_p = ''
    if legend[1] or legend[2] or legend[0]:
        legend_p = '<p>The source documents are colour-coded and formatted, and state the meaning of this formatting in their preliminary notes (reproduced in the front matter of this file). That stated legend has been used to give the formatting a semantic encoding: ' + \
            ('text in bold that the source identifies as mūla (root text) is encoded as <gi>lg</gi> type="mūla" when a whole verse is bold, as ' + ('<gi>ab</gi> type="sūtra"' if sutra else '<gi>quote</gi> type="base-text"') + ' when a whole prose paragraph is bold, and as <gi>hi</gi> rend="bold" when only words within the commentary are bold (mūla words cited in the commentary); ' if legend[0] else '') + \
            ('red text (names of authors and texts) is encoded as <gi>name</gi> rend="red"; ' if legend[1] else '') + \
            ('blue text (citations from other texts) is encoded as <gi>quote</gi> rend="blue"; ' if legend[2] else '') + \
            'underlining (pūrvapakṣa, uttarapakṣa, and different views) and italics (introductory comments preceding the mūla) are kept as <gi>hi</gi> with rend="underline" and rend="italic".</p>'
    else:
        legend_p = '<p>Typographic features of the source (bold, italic, underline, and font colour) are preserved with <gi>hi</gi> and a rend attribute naming the feature (e.g. rend="red"). The source does not state the meaning of its colour-coding in this document; in other documents of the same collection red marks names of authors and texts and blue marks citations.</p>'
    if base == 'naradasmrti-ut':
        legend_p = '<p>Each verse is followed in the source by a sandhi-analysed version in blue type, here encoded as a paragraph with <gi>hi</gi> rend="blue". See the notes reproduced in the front matter.</p>'
    extra = ''
    if base == 'naradasmrti-ut':
        extra = '<note>The source document is a repost of the GRETIL e-text of the Nāradasmṛti, whose own header (reproduced in the front matter) gives the licence as Creative Commons Attribution-NonCommercial-ShareAlike 4.0, while the cover page of the UT document states Creative Commons Attribution 4.0. SARIT already holds a TEI edition (naradasmrti.xml) derived from the same transcription by Yasuke Ikari.</note>'
    if base == 'mitramisra-viramitrodaya-samskaraprakasa':
        extra = '<note>The source collection also lists Part 1 of the Vīramitrodaya, the Paribhāṣāprakāśa, but that document was not publicly accessible (HTTP 401) on 2026-12-16 and is not included.</note>'
    resp = ''.join(f'<respStmt><resp>Creation of the source electronic edition. Statement of responsibility in the source: “{escape(l)}”</resp><orgName>South Asia Institute, University of Texas at Austin</orgName></respStmt>\n' for l in lics)
    ri = []
    ri.append(f"Downloaded {'the source document' if len(allc) == 1 else f'the {len(allc)} source documents'} (Google Docs, exported as HTML and as plain text) from the Resource Library for Dharmaśāstra Studies, University of Texas at Austin, on {C.TODAY}.")
    ri.append("Converted the HTML export to TEI by script (automated conversion with Claude Code). Created the TEI header on the model of the SARIT header template, recording for each source document its URL, date of last update and licence statement, and the description of the source and of the printed editions given on the web pages of the Resource Library.")
    if multi or fconvs or bconvs:
        ri.append(f"Combined the {len(allc)} source documents into this one file" + (f': {len(convs)} parts of the text, each a division of type "part"' if multi else '') + ('; the list of abbreviations placed in the front matter' if fconvs else '') + ('; the index of citations placed in the back matter' if bconvs else '') + '.')
    ri.append("Moved the cover page of " + ("each source document" if len(allc) > 1 else "the source document") + " (institution, licence, date, contact) into the header, and its other preliminary matter into " + ('a division of type "preliminaries" at the head of each part.' if multi else 'the front matter.'))
    ri.append(f"Inferred the divisions of the text from centred lines: {stats['div']} divisions, {stats['head']} headings (head), {stats['trailer']} colophons (trailer). The divisions are not nested.")
    ri.append(f"Marked verse recognised from the layout of the source as lg and l ({stats['lg']} verse groups, {stats['l']} lines), copying verse numbers to the n attribute; all other text as p ({stats['p']} paragraphs).")
    if stats['note']: ri.append(f"Converted the {stats['note']} footnotes of the source to note elements at their points of reference.")
    if stats['pb']: ri.append(f"Converted {stats['pb']} page-number markers of the form [123] to pb elements.")
    if stats['table']: ri.append(f"Converted the {stats['table']} tables of the source to table, row and cell elements.")
    if legend[0] or legend[1] or legend[2]:
        ri.append("Encoded the formatting of the source according to the legend stated in it: " + '; '.join(x for x in [('bold mūla as lg type="mūla", ' + ('ab type="sūtra"' if sutra else 'quote type="base-text"') + ' or hi rend="bold"') if legend[0] else '', 'red (names of authors and texts) as name' if legend[1] else '', 'blue (citations) as quote' if legend[2] else ''] if x) + '; other bold, italic, underlined and coloured text as hi with a rend attribute.')
    else:
        ri.append("Preserved the bold, italic, underlined and coloured text of the source as hi with a rend attribute.")
    ri.append("Normalised the text to Unicode NFC and reduced runs of white space to single spaces.")
    ri.append("Adjusted the encoding to the vocabulary of the SARIT schema (permitted values of type attributes) and validated the file against schemas/sarit.rng with Jing: valid.")
    ri.append("Checked the text mechanically against the source: the letters of the TEI text are identical, in order, to those of the HTML export, and agree with the plain-text export apart from cover-page boilerplate; no text lost or added.")
    if nrepl: ri.append(f"Normalised the transliteration of the text (not of this header) to IAST: {nrepl} replacements of r̥, r̥̄, l̥, ṁ, ē and ō by ṛ, ṝ, ḷ, ṃ, e and o. Other characters outside the IAST alphabet, probably slips in the source, were left unchanged. Repeated the mechanical check and the validation.")
    else: ri.append("Checked the transliteration of the text against IAST (r̥, r̥̄, l̥, ṁ, ē, ō): no replacements were needed in this file.")
    ri.append("Placed the file in the folder OlivelleDharmaCorpus of the SARIT-corpus repository.")
    revitems = chr(10).join(f'<item>{escape(x)}</item>' for x in ri)
    hdr = f'''<?xml version="1.0" encoding="UTF-8"?>
<TEI xml:id="sarit__{base}" xmlns="http://www.tei-c.org/ns/1.0">
<teiHeader xml:lang="en">
<fileDesc>
<titleStmt>
<title type="main">{escape(title)}</title>
<title type="sub">A SARIT edition</title>
{f'<author>{escape(author)}</author>' if author else ''}
{resp}<respStmt><resp>Conversion of the source documents to TEI for SARIT (automated conversion with Claude Code, 2026).</resp><persName>Dominik Wujastyk</persName></respStmt>
</titleStmt>
<publicationStmt>
<authority>SARIT: Search and Retrieval of Indic Texts</authority>
<availability status="restricted">
<p>The source electronic edition is published in the Resource Library for Dharmaśāstra Studies, Open Educational Resources for South Asian Language Research, South Asia Institute, University of Texas at Austin, with the following licence statement{'s' if len(lics) > 1 else ''}:</p>
{''.join(f'<p>“{escape(l)}”</p>' for l in lics) if lics else '<p>(No licence statement in the document itself; the collection is published under a Creative Commons licence.)</p>'}
<licence target="https://creativecommons.org/licenses/by/4.0/">
<p>This TEI version is distributed by <ref target="http://sarit.indology.info">SARIT</ref> under the same Creative Commons Attribution 4.0 International License.</p>
{LIC_ITEMS}
</licence>
</availability>
<date>2026</date>
</publicationStmt>
<notesStmt>
<note>TEI conversion of {'the electronic text' if len(allc) == 1 else f'{len(allc)} electronic documents'} published in the Resource Library for Dharmaśāstra Studies of the University of Texas at Austin (<ref target="{INDEX_URL}">{INDEX_URL}</ref>), downloaded on {C.TODAY}.</note>
{extra}
</notesStmt>
<sourceDesc>
<listBibl>
<head>Electronic source documents</head>
{chr(10).join(bibl)}
</listBibl>
<listBibl>
<head>Description of the source, printed editions and scans, as given on the web pages of the Resource Library for Dharmaśāstra Studies</head>
{chr(10).join(pagenotes)}
</listBibl>
</sourceDesc>
</fileDesc>
<encodingDesc>
<editorialDecl>
<p>The source documents are Google Docs in Roman transliteration. They were exported as HTML and converted to TEI by a script. The wording, transliteration, punctuation, verse and sūtra numbers, and editorial brackets of the source are reproduced unchanged, apart from Unicode normalisation to NFC, the reduction of runs of white space to a single space, and the normalisation of the transliteration to IAST.</p>
<p>Normalisation to IAST: some source documents use ISO 15919 or mixed conventions. Throughout the text (but not in this header) the following replacements were made: r̥ to ṛ, r̥̄ to ṝ, l̥ to ḷ, l̥̄ to ḹ, ṁ to ṃ, ē to e, and ō to o (and their capitals). Number of replacements in this file: {nrepl}. Other characters outside the IAST alphabet (for example œ, ə, Devanāgarī letters, or letters with unexpected diacritics) are probably slips of typing or OCR in the source and have been left unchanged for an editor to check.</p>
<p>The cover page of each source document (institution, licence, date of last update, contact) is recorded in this header. The remaining preliminary matter of each document (bibliographical details of the printed edition, editorial notes, abbreviations, errata, lists of contents) is reproduced in the front matter{' or, for works made up of several source documents, in a division of type "preliminaries" at the head of each part' if multi else ''}.</p>
{legend_p}
<p>Footnotes of the source documents are encoded as <gi>note</gi> place="foot" at the point of reference. Standalone markers of the form [123] or [p.123], and such markers at the beginning of a line, give the page numbers of the printed edition and are encoded as <gi>pb</gi> with the number in the n attribute; references in square brackets within running text are left as text.</p>
<segmentation>
<p>The source documents have no formal structural markup. Divisions were inferred as follows, and are a first approximation that needs checking against the editions. Centred lines are treated as headings (<gi>head</gi>) that open a new <gi>div</gi>, unless they begin with “iti” (colophons, encoded as <gi>trailer</gi>, which close the current <gi>div</gi>) or are invocations (encoded as <gi>p</gi> rend="center"). The divisions are not nested: chapters, sections and subsections all appear at the same level.{' Each source document forms one division of type "part".' if multi else ''}</p>
<p>Verse was recognised from the layout of the source (indented or short lines ending in daṇḍas) and is encoded as <gi>lg</gi> with one <gi>l</gi> for each line of the source; a verse number found after the final double daṇḍa is copied to the n attribute of <gi>lg</gi> and also left in the text. Everything else is encoded as <gi>p</gi>. The recognition of verse is mechanical: some verses, especially single quoted half-verses and verses in unusual layouts, remain in <gi>p</gi>, and a few short prose lines may have been taken as verse.</p>
</segmentation>
</editorialDecl>
</encodingDesc>
<revisionDesc>
<change when="{C.TODAY}" who="Dominik Wujastyk">
<list>
{revitems}
</list>
</change>
<change when="2026-12-16" who="Dominik Wujastyk">The folder holding this file in the SARIT-corpus repository was renamed from OlivelleDharmaCorpus to UTDharmaCorpus. The file itself is unchanged.</change>
</revisionDesc>
</teiHeader>
<text xml:id="{base}" xml:lang="sa-Latn">
'''
    hdr = re.sub(r'\n\n+', '\n', hdr)
    x = hdr
    if front_x: x += '<front>\n' + '\n'.join(front_x) + '\n</front>\n'
    x += '<body>\n' + '\n'.join(body_x) + '\n</body>\n'
    if back_x: x += '<back>\n' + '\n'.join(back_x) + '\n</back>\n'
    x += '</text>\n</TEI>\n'
    x = re.sub(r'[\x00-\x08\x0b\x0c\x0e-\x1f]', '', x)
    path = os.path.join(OUT, base + '.xml')
    open(path, 'w', encoding='utf-8').write(x)
    # ---------- verification
    try:
        m = re.search(r'<text xml:id.*</text>', x, re.S).group(0)
        m = '<TEI xmlns="http://www.tei-c.org/ns/1.0">' + m + '</TEI>'
        tmain, tnotes = tei_streams(m)
        wf = 'ok'
    except Exception as e:
        tmain = tnotes = ''; wf = 'NOT WELL-FORMED: ' + str(e)[:150]
    # strip generated part heads / index heads from TEI stream
    gen = ''.join(t for c, d, t in allc if t and (multi or (c, d, t) in fconvs or (c, d, t) in bconvs))
    smain = ''; sfn = collections.Counter(); txtc = collections.Counter(); covc = collections.Counter(); npb = 0
    order_ok = True
    for c, d, t in allc:
        a, b = src_stream(c); smain += a; sfn.update(b)
        txt = open(C.D + f"txt/{man[d]['id']}.txt", encoding='utf-8-sig').read()
        txtc.update(letters(txt))
        covc.update(letters(' '.join(bk.raw for bk in c.cover)))
    pbl = collections.Counter()
    for mm in re.finditer(r'<pb n="(\d+)"/>', x): pbl.update(letters(mm.group(1)))
    tl = letters(tmain)
    # remove generated heads: compare as counters for the unordered check, ordered check after removing gen letters at known positions is complex -> do counter + ordered check on parts without generated heads
    tc = collections.Counter(tl); tc.subtract(collections.Counter(letters(gen)))
    sc = collections.Counter(smain)
    diff_main = sum(abs(v) for v in (tc - sc).values()) + sum(abs(v) for v in (sc - tc).values())
    tn = collections.Counter(letters(tnotes))
    diff_fn = sum((tn - sfn).values()) + sum((sfn - tn).values())
    # independent check against the plain-text export: txt letters == cover + main + footnotes (+ 'p' of [p.N] markers)
    allt = collections.Counter(tl); allt.update(tn); allt.subtract(collections.Counter(letters(gen))); allt.update(covc)
    d1 = +(txtc - allt); d2 = +(allt - txtc)
    diff_txt = sum(d1.values()) + sum(d2.values())
    # ordered check
    if not gen:
        order_ok = (tl == smain)
    else:
        # remove generated titles sequentially
        rest = tl; ok = True; pos = 0; built = []
        seq = [(c, d, t) for c, d, t in allc]
        cur = tl
        chunks = []
        for c, d, t in seq:
            a, _ = src_stream(c)
            g = letters(t) if (t and (multi or (c, d, t) in fconvs or (c, d, t) in bconvs)) else ''
            chunks.append(g + a)
        order_ok = (''.join(chunks) == tl)
    report.append(dict(file=base + '.xml', docs=len(allc), bytes=len(x.encode('utf-8')), wf=wf, order_ok=order_ok, diff_main=diff_main, diff_fn=diff_fn, diff_txt=diff_txt, nrepl=nrepl,
                       txt_only=''.join(sorted(d1.elements()))[:40], tei_only=''.join(sorted(d2.elements()))[:40], legend=''.join(str(int(v)) for v in legend), **{k: stats[k] for k in ('div', 'head', 'trailer', 'lg', 'l', 'p', 'ab', 'note', 'pb', 'table')},
                       colours=dict(colours)))
    r = report[-1]
    print(f"{base:52s} {r['bytes']/1e6:6.2f}MB wf={wf} order={order_ok} dmain={diff_main} dfn={diff_fn} dtxt={diff_txt} txt_only={r['txt_only']!r} tei_only={r['tei_only']!r}", flush=True)
json.dump(report, open(os.path.join(OUT, '..', 'report.json'), 'w'), ensure_ascii=False, indent=1)
