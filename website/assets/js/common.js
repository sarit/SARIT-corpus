/* SARIT search — shared helpers (catalogue, citations, display). */
(function (G) {
  'use strict';
  const S = G.SARIT_SITE || { base: '/', repo: '', branch: 'main' };
  const T = G.SaritTranslit;

  let catPromise = null;
  function catalogue() {
    if (!catPromise) {
      catPromise = fetch(S.base + 'data/catalogue.json').then(r => {
        if (!r.ok) throw new Error('The text catalogue could not be loaded (' + r.status + '). Has the data been built?');
        return r.json();
      }).then(list => {
        const byId = new Map();
        list.forEach((t, i) => { t.order = i; byId.set(t.id, t); });
        return { list, byId };
      });
    }
    return catPromise;
  }

  function esc(s) {
    return String(s == null ? '' : s).replace(/[&<>"']/g, c => ({ '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;' }[c]));
  }

  function xmlUrl(t, line) {
    const path = t.file.split('/').map(encodeURIComponent).join('/');
    const repo = t.repo ? 'https://github.com/' + t.repo : S.repo;
    return repo + '/blob/' + (t.branch || S.branch) + '/' + path + (line ? '#L' + line : '');
  }
  function readerUrl(id, seg) {
    return S.base + 'read.html?t=' + encodeURIComponent(id) + (seg != null ? '&s=' + seg + '#s' + seg : '');
  }

  function authorsOf(t) { return (t.authors || []).filter(Boolean).join(', '); }

  function locLabel(loc) { return loc ? 'ed. ' + loc : ''; }

  // A citation string for a hit or segment.
  function citation(t, h) {
    const today = new Date().toISOString().slice(0, 10);
    const parts = [];
    let head = t.title;
    const au = authorsOf(t);
    if (au) head = au + ', ' + head;
    parts.push(head);
    if (h.ref) parts.push(h.ref);
    if (h.ctx) parts.push('[' + h.ctx + ']');
    if (h.loc) parts.push(locLabel(h.loc));
    if (h.kind === 'n') parts.push('(note)');
    if (h.kind === 'v') parts.push('(variant reading)');
    let s = parts.join(', ') + '.';
    if (t.source && t.source.length) s += ' Source: ' + t.source[0].replace(/\.$/, '') + '.';
    s += ' ' + (t.coll === 'GRETIL' ? 'GRETIL TEI e-text' : t.coll === 'Dharma' ? 'TEI e-text from the Resource Library for Dharmaśāstra Studies (Univ. of Texas at Austin)' : 'SARIT e-text') + ', ' + (t.repo ? t.repo + ' ' : '') + t.file + ', line ' + h.line + ', ' + xmlUrl(t, h.line) + ' (accessed ' + today + ').';
    return s;
  }

  // ---------------- display script ----------------
  // The reader's choice of display script ('orig', 'iast' or 'deva') is kept in the
  // browser, so that the search page and the reading page agree and remember it.
  const SCRIPTS = ['orig', 'iast', 'deva'], SCRIPT_KEY = 'sarit-display-script';
  function getScript() {
    try { const v = localStorage.getItem(SCRIPT_KEY); return SCRIPTS.includes(v) ? v : 'orig'; } catch (e) { return 'orig'; }
  }
  function setScript(v) {
    try { if (SCRIPTS.includes(v)) localStorage.setItem(SCRIPT_KEY, v); } catch (e) { }
  }

  // A rough test for passages in English (prefaces, editors' notes, headings), which must
  // not be converted to Devanagari. A word counts as English if it is a common English
  // word or, being longer than two letters, contains a letter that IAST does not use
  // (f, q, w, x, z; a lone x often marks a lost syllable).
  const EN_WORDS = new Set(('the of and in to is by for with this that from as on are was were or at be it not which ' +
    'have has been his their its but an these those also see there here when where who what into than then other such ' +
    'only all any may can will should would edition editor edited text texts page pages volume chapter section part ' +
    'note notes preface introduction contents abbreviations index table according reading readings manuscript ' +
    'manuscripts printed published university press translation translated commentary verse verses').split(' '));
  function looksEnglish(text) {
    if (T.hasDeva(text)) return false;
    const words = text.toLowerCase().match(/[a-z\u00c0-\u024f\u1e00-\u1eff]+/g) || [];
    if (!words.length) return false;
    let en = 0;
    for (const w of words) if (EN_WORDS.has(w) || (w.length > 2 && /[fqwxz]/.test(w))) en++;
    return en >= 2 ? en / words.length >= 0.15 : (en === 1 && words.length <= 3);
  }

  // A function that converts pieces of the passage `text` to the chosen script.
  // The decision whether the passage is English is made on the whole passage.
  function converter(text, script) {
    if (script === 'iast') return s => T.devaToIAST(s);
    if (script === 'deva' && !looksEnglish(text)) return s => T.hasDeva(s) ? s : T.iastToDeva(s);
    return s => s;
  }

  // ---------------- formatting of the source ----------------
  // A formatting value is a list of codes: b, i, u, s (bold, italic, underlined, struck out),
  // a colour name or #rrggbb, and bg#rrggbb for a background colour.
  function fmtAttr(f) {
    const cls = [];
    let style = '';
    for (const k of f.split(' ')) {
      if (/^#[0-9a-f]{6}$/.test(k)) style += 'color:' + k + ';';
      else if (/^bg#[0-9a-f]{6}$/.test(k)) style += 'background-color:' + k.slice(2) + ';';
      else if (/^[a-z]+$/.test(k)) cls.push('f-' + k);
    }
    return (cls.length ? ' class="' + cls.join(' ') + '"' : '') + (style ? ' style="' + style + '"' : '');
  }

  // Move the ends of formatting spans that fall inside a word to the end of that word.
  // Needed before roman text is converted to Devanagari piece by piece: a word cut in
  // two would be converted wrongly.
  const LETTER = /[\p{L}\p{M}]/u;
  function snapToWords(text, fmt) {
    const snap = x => { while (x > 0 && x < text.length && LETTER.test(text[x - 1]) && LETTER.test(text[x])) x++; return x; };
    const out = [];
    let prev = 0;
    for (const [a, b, f] of fmt) {
      const s = Math.max(snap(a), prev), e = snap(b);
      if (s < e) { out.push([s, e, f]); prev = e; }
    }
    return out;
  }

  // Render a passage in the chosen script, with optional search highlights (hls: [start, end]),
  // formatting spans (fmt: [start, end, formatting]) and pieces of HTML to insert at given
  // positions (inserts: [position, html]). All three lists are in order of position.
  function renderText(text, hls, script, fmt, inserts) {
    hls = hls || []; fmt = fmt || []; inserts = inserts || [];
    const conv = converter(text, script);
    if (fmt.length && script === 'deva' && !T.hasDeva(text) && !looksEnglish(text)) fmt = snapToWords(text, fmt);
    const cuts = new Set([0, text.length]);
    for (const h of hls) { cuts.add(h[0]); cuts.add(h[1]); }
    for (const f of fmt) { cuts.add(f[0]); cuts.add(f[1]); }
    for (const x of inserts) cuts.add(x[0]);
    const pts = Array.from(cuts).filter(x => x >= 0 && x <= text.length).sort((x, y) => x - y);
    let out = '', hi = 0, fi = 0, ii = 0;
    for (let k = 0; k < pts.length; k++) {
      const a = pts[k];
      while (ii < inserts.length && inserts[ii][0] <= a) out += inserts[ii++][1];
      if (k === pts.length - 1) break;
      while (hi < hls.length && hls[hi][1] <= a) hi++;
      while (fi < fmt.length && fmt[fi][1] <= a) fi++;
      const marked = hi < hls.length && hls[hi][0] <= a;
      const f = fi < fmt.length && fmt[fi][0] <= a ? fmt[fi][2] : '';
      let h = esc(conv(text.slice(a, pts[k + 1]))).replace(/\u2028/g, '\n');
      if (f) h = '<span' + fmtAttr(f) + '>' + h + '</span>';
      out += marked ? '<mark>' + h + '</mark>' : h;
    }
    while (ii < inserts.length) out += inserts[ii++][1];
    return out;
  }

  function scriptClass(text, script) {
    if (script === 'deva') return looksEnglish(text) ? 'latn' : 'deva';
    if (script === 'iast') return 'latn';
    return T.hasDeva(text) ? 'deva' : 'latn';
  }

  async function copyText(s, btn) {
    try {
      await navigator.clipboard.writeText(s);
    } catch (e) {
      const ta = document.createElement('textarea');
      ta.value = s; document.body.appendChild(ta); ta.select();
      try { document.execCommand('copy'); } catch (e2) { }
      ta.remove();
    }
    if (btn) { const o = btn.textContent; btn.textContent = 'Copied'; setTimeout(() => btn.textContent = o, 1200); }
  }

  function fmtNum(n) { return n.toLocaleString('en'); }
  function fmtSize(chars) {
    if (chars > 1e6) return (chars / 1e6).toFixed(1) + ' M chars';
    if (chars > 1e3) return Math.round(chars / 1e3) + ' k chars';
    return chars + ' chars';
  }

  G.SaritCommon = { S, catalogue, esc, xmlUrl, readerUrl, citation, renderText, scriptClass, converter, looksEnglish, getScript, setScript, copyText, fmtNum, fmtSize, authorsOf, locLabel };
})(self);
