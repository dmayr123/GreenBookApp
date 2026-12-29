// Checks the web version against the Shiny app's own output.
//
// Make the reference files first (reference_pages.R, reference_search.R),
// serve web/, open /dist/ and load this script, then call:
//   await GBTest.pages('now', 1)   await GBTest.search()   await GBTest.table()
// Each returns how many cases ran and the first few differences.
(function () {
  'use strict';
  function get(f) {
    return fetch('/tests/ref/' + f).then(function (r) {
      if (!r.ok) throw new Error(f + ' ' + r.status);
      return r.json();
    });
  }
  var MARKS = /^(avail-|badge-|cat-|disp-|note-|flag-|src-badge|tier|dose-|disclaimer|stale|info|muted|ae-|label-primary|doc-link|cite|what-is)/;

  // Everything a reader can see or click: the text, every link, every colored
  // badge or alert, bar lengths. Layout wrappers are ignored.
  function digest(root) {
    root.querySelectorAll('script').forEach(function (s) { s.remove(); });
    var marks = [];
    root.querySelectorAll('*').forEach(function (e) {
      if (e.id === 'go_pioneer') { marks.push('pioneer:' + e.textContent.trim()); return; }
      if (e.tagName === 'A') marks.push('a:' + e.getAttribute('href'));
      if (/^(B|STRONG|SUP|SUB|TABLE|TR|TD|LI|P|BR|I|EM|HR|H3|H5)$/.test(e.tagName)) marks.push(e.tagName);
      var c = Array.from(e.classList).filter(function (x) { return MARKS.test(x) && x !== 'avail-none'; });
      if (c.length) marks.push(c.sort().join('.') + '|' + e.textContent.replace(/\s+/g, ''));
      if (/width/.test(e.getAttribute('style') || '')) marks.push(e.getAttribute('style'));
    });
    var text = root.textContent;
    return { text: text.replace(/\s+/g, ''), marks: marks.join('\n'),
             // Stray or missing spaces beside punctuation, which text ignores.
             spaces: (text.match(/\s[,.;:)]/g) || []).length };
  }
  function firstDiff(a, b) {
    var i = 0;
    while (i < a.length && a[i] === b[i]) i++;
    return { app: a.slice(Math.max(0, i - 40), i + 80), web: b.slice(Math.max(0, i - 40), i + 80) };
  }

  async function pages(mode, shard) {
    var ref = await get('pages-' + mode + '-' + shard + '.json');
    var today = new Date(ref.today + 'T12:00:00');
    var bad = [], spaces = 0, seen = {}, chars = 0;
    async function one(r) {
      var p = await (seen[r.id] = seen[r.id] || GB.loadDrug(r.id));
      var el = document.createElement('div');
      GB.renderDrug(el, p, r.species, today);
      var app = digest(new DOMParser().parseFromString(r.html, 'text/html').body), web = digest(el);
      chars += app.text.length;
      if (web.spaces > app.spaces) spaces++;
      if (app.text !== web.text) bad.push({ id: r.id, species: r.species, text: firstDiff(app.text, web.text) });
      else if (app.marks !== web.marks) bad.push({ id: r.id, species: r.species, marks: firstDiff(app.marks, web.marks) });
    }
    for (var i = 0; i < ref.pages.length; i += 24) await Promise.all(ref.pages.slice(i, i + 24).map(one));
    return { mode: mode, shard: shard, today: ref.today, compared: ref.pages.length,
             products: Object.keys(seen).length, chars: chars, different: bad.length,
             moreStraySpaces: spaces, examples: bad.slice(0, 4) };
  }

  async function search() {
    var cases = await get('search.json'), d = await GB.loadIndex(), w = await GB.loadWide(d.n);
    var bad = [], rows = 0;
    cases.forEach(function (c) {
      var ids = GB.search(d, w, c).map(function (i) { return d.id[i]; });
      rows += c.ids.length;
      if (ids.join() !== c.ids.join()) bad.push({ query: c.query, species: c.species, cats: c.cats, deep: c.deep, app: c.ids.length, web: ids.length });
    });
    return { compared: cases.length, rows: rows, different: bad.length, examples: bad.slice(0, 5) };
  }

  // Every cell of the results table, for every product.
  async function table() {
    var ref = (await get('table.json')).x.tag.attribs, d = await GB.loadIndex(), bad = [];
    var cols = ref.columns.filter(function (c) { return c.show !== false; });
    var at = {};
    d.id.forEach(function (id, i) { at[id] = i; });
    ref.data.proprietaryNameId.forEach(function (id, k) {
      var tds = GB.rowElement(d, at[id]).children;
      cols.forEach(function (c, j) {
        var box = document.createElement('div');
        if (c.cell && c.id !== 'Product') box.innerHTML = c.cell[k]; else box.textContent = ref.data[c.id][k];
        var same = c.cell && c.id !== 'Product' ? box.innerHTML === tds[j].innerHTML : box.textContent === tds[j].textContent;
        if (!same) bad.push({ id: id, col: c.id, app: box.innerHTML, web: tds[j].innerHTML });
      });
    });
    return { products: ref.data.proprietaryNameId.length, columns: cols.map(function (c) { return c.id; }),
             different: bad.length, examples: bad.slice(0, 5) };
  }
  window.GBTest = { pages: pages, search: search, table: table };
})();
