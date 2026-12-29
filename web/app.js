// ---------------------------------------------------------------------------
// app.js -- searching and moving between pages
//
// All clinical content is HTML made in R by web/pages.R. This file finds
// products, fetches the finished page and shows it. The only things it decides
// are the two that depend on today's date (see finishDates).
//
// The search mirrors R/search.R: norm_text, tokenize_query, score_matches and
// search_drugs. If one changes, change both; web/tests/ compares them.
// ---------------------------------------------------------------------------
(function () {
  'use strict';

  var $ = function (id) { return document.getElementById(id); };
  var cfg = document.body.dataset;
  var FDA = 'https://animaldrugsatfda.fda.gov/adafda/views/#/search';

  // -- search ---------------------------------------------------------------

  function norm(x) {
    return (x || '').toLowerCase().replace(/[^a-z0-9]+/g, '');
  }

  function tokenize(query) {
    return (query || '').trim().split(/\s+/).map(norm).filter(Boolean);
  }

  function score(d, i, tokens, full) {
    var name = d.nameKey[i], ing = d.ingKey[i], app = d.appKey[i], key = d.searchKey[i];
    var s = 0;
    // The whole query without its spaces outweighs any one short token.
    if (full) {
      if (name === full) s += 300;
      else if (name.startsWith(full)) s += 150;
      if (name.includes(full)) s += 100;
    }
    tokens.forEach(function (t) {
      if (name === t) s += 100;
      else if (name.startsWith(t)) s += 40;
      if (name.includes(t)) s += 20;
      if (app === t) s += 60;
      if (ing.includes(t)) s += 15;
      if (key.includes(t)) s += 5;
    });
    return s;
  }

  // Row numbers of the matches, best first. Rows arrive from R already in
  // name order, so equal scores stay in name order. `wide` is the longer text
  // searched when "Also search indications and strengths" is ticked.
  function search(d, wide, o) {
    var tokens = tokenize(o.query), full = norm(o.query);
    var hay = o.deep ? wide : d.searchKey;
    var cats = o.cats && o.cats.length ? new Set(o.cats) : null;
    var out = [];
    for (var i = 0; i < d.id.length; i++) {
      if (!o.withdrawn && d.withdrawn[i]) continue;
      if (cats && !cats.has(d.types[d.type[i]])) continue;
      if (o.species && o.species !== 'any' && !d.groups[i].includes(o.species)) continue;
      if (tokens.length) {
        var h = hay[i];
        if (!tokens.every(function (t) { return h.includes(t); }) &&
            !(full && h.includes(full))) continue;
      }
      out.push({ i: i, s: tokens.length ? score(d, i, tokens, full) : 0 });
    }
    out.sort(function (a, b) { return b.s - a.s || a.i - b.i; });
    return out.map(function (x) { return x.i; });
  }

  // -- loading --------------------------------------------------------------

  function getJSON(url) {
    return fetch(url + '?v=' + cfg.version).then(function (r) {
      if (!r.ok) throw new Error(url + ': HTTP ' + r.status);
      return r.json();
    });
  }

  // A failed download is forgotten, so the next attempt tries again.
  var cache = {};
  function load(name, check) {
    if (!cache[name]) {
      cache[name] = getJSON('data/' + name + '.json').then(function (d) {
        if (!check(d)) throw new Error(name + ' is incomplete');
        return d;
      });
      cache[name].catch(function () { delete cache[name]; });
    }
    return cache[name];
  }

  var COLUMNS = ['id', 'name', 'ingredients', 'type', 'status', 'labeler', 'form',
                 'species', 'application', 'groups', 'withdrawn',
                 'searchKey', 'nameKey', 'ingKey', 'appKey'];
  function loadIndex() {
    return load('search', function (d) {
      return d.n > 0 && COLUMNS.every(function (c) {
        return Array.isArray(d[c]) && d[c].length === d.n;
      });
    });
  }
  function loadWide(n) {
    return load('search-wide', function (d) { return Array.isArray(d) && d.length === n; });
  }
  function loadDrug(id) {
    return getJSON('data/drugs/' + id + '.json').then(function (p) {
      if (p.id !== id || !p.pre || !p.dose || !p.dose.any || !p.ae || !p.post)
        throw new Error('drug ' + id + ' is incomplete');
      return p;
    });
  }

  function showError(el, what) {
    el.innerHTML = '<div class="load-error" role="alert"><strong>' + what +
      ' could not be loaded.</strong> Nothing is shown, including any shortage, recall or ' +
      'safety alerts. Check your connection and <a href="">reload the page</a>, or use ' +
      '<a href="' + FDA + '" target="_blank" rel="noopener">Animal Drugs @ FDA</a>.</div>';
    el.querySelector('a').onclick = function (e) { e.preventDefault(); location.reload(); };
  }

  // -- drug page ------------------------------------------------------------

  function drugHTML(p, species) {
    var pick = function (part) { return part[species] !== undefined ? part[species] : part.any; };
    return p.pre + pick(p.dose) + pick(p.ae) + p.post;
  }

  // What R cannot know at build time: how old the page is when it is read.
  function finishDates(root, today) {
    var day = Date.UTC(today.getFullYear(), today.getMonth(), today.getDate());
    root.querySelectorAll('.gb-checked').forEach(function (el) {
      if ((day - Date.parse(el.dataset.checked)) / 864e5 > Number(cfg.staleDays)) {
        el.append(' — over two weeks ago, so this may be out of date');
        var line = el.closest('.avail-none');
        if (line) line.classList.add('stale');
      }
    });
    root.querySelectorAll('a[data-published]').forEach(function (a) {
      var year = parseInt(a.dataset.published, 10);
      if (year < today.getFullYear() - Number(cfg.guidelineYears)) {
        var list = a.parentNode;
        a.remove();
        if (!list.querySelector('a'))
          list.innerHTML = '<p class="muted">No mapped guidance for this drug class.</p>';
      }
    });
  }

  function renderDrug(el, p, species, today) {
    el.innerHTML = drugHTML(p, species);
    finishDates(el, today);
  }

  // -- state and addresses --------------------------------------------------
  //
  // The address holds the whole state, so Back works and any page can be
  // bookmarked or sent to someone:
  //   #/   #/results?q=...&species=cattle   #/drug/123?species=cattle

  var boxes = Array.prototype.slice.call(document.querySelectorAll('input[name=cats]'));
  var ALL = boxes.map(function (b) { return b.value; });
  var state = { query: '', species: 'any', cats: ALL, deep: false, withdrawn: false };
  var table = { sort: null, desc: false, page: 0, size: 25, scroll: 0 };

  function resultsHash() {
    var p = new URLSearchParams();
    if (state.query) p.set('q', state.query);
    if (state.species !== 'any') p.set('species', state.species);
    if (state.cats.length !== ALL.length) p.set('types', state.cats.join('|'));
    if (state.deep) p.set('deep', '1');
    if (state.withdrawn) p.set('withdrawn', '1');
    var s = p.toString();
    return '#/results' + (s ? '?' + s : '');
  }
  function drugHash(id) {
    return '#/drug/' + id + (state.species !== 'any' ? '?species=' + state.species : '');
  }
  function validSpecies(s) {
    return Array.prototype.some.call($('species_sel').options, function (o) {
      return o.value === s;
    }) ? s : 'any';
  }

  var current = null;          // which view is on screen
  var visit = 0;               // ignores downloads that finish after moving on

  function show(view) {
    ['home', 'results', 'drug'].forEach(function (v) { $('view-' + v).hidden = v !== view; });
    current = view;
  }

  function route() {
    var m = location.hash.match(/^#\/(results|drug)(?:\/(\d+))?(?:\?(.*))?$/);
    var q = new URLSearchParams(m && m[3] || '');
    var from = current;
    if (from === 'results') table.scroll = window.scrollY;   // for coming back
    visit++;

    if (m && m[1] === 'drug' && m[2]) {
      state.species = validSpecies(q.get('species'));
      show('drug');
      openDrug(Number(m[2]));
    } else if (m && m[1] === 'results') {
      var types = q.get('types');
      var before = resultsHashSeen;
      state = {
        query: q.get('q') || '',
        species: validSpecies(q.get('species')),
        cats: types === null ? ALL : ALL.filter(function (c) { return types.split('|').includes(c); }),
        deep: q.get('deep') === '1',
        withdrawn: q.get('withdrawn') === '1'
      };
      if (resultsHash() !== before) { table.page = 0; table.sort = null; table.scroll = 0; }
      fillControls();
      show('results');
      var y = table.scroll;
      update().then(function () { window.scrollTo(0, y); });
    } else {
      show('home');
      document.title = 'Green Book Drug Finder';
      window.scrollTo(0, 0);
      loadIndex().catch(function () {});     // ready before the first search
    }
  }

  // -- results --------------------------------------------------------------

  var resultsHashSeen = null;
  var hits = [];

  function fillControls() {
    $('query').value = state.query;
    $('species_sel').value = state.species;
    boxes.forEach(function (b) { b.checked = state.cats.includes(b.value); });
    $('deep').checked = state.deep;
    $('withdrawn').checked = state.withdrawn;
  }

  function update() {
    var mine = visit;
    var opt = $('species_sel').selectedOptions[0];
    $('species_badge').hidden = state.species === 'any';
    $('species_badge').textContent = opt ? opt.textContent : '';
    document.title = (state.query || (state.species !== 'any' && opt.textContent) || 'All products') +
      ' · Green Book Drug Finder';
    resultsHashSeen = resultsHash();
    var asked = resultsHashSeen;
    if (!hits.length) $('results').innerHTML = '<div class="loading">Loading…</div>';

    return loadIndex().then(function (d) {
      if (!state.deep) return [d, null];
      return loadWide(d.n).then(function (w) { return [d, w]; });
    }).then(function (dw) {
      if (mine !== visit || asked !== resultsHash()) return;
      hits = search(dw[0], dw[1], state);
      var q = state.query.trim();
      $('result_count').textContent = hits.length.toLocaleString('en-US') + ' product' +
        (hits.length === 1 ? '' : 's') + (q ? ' matching "' + q + '"' : '');
      drawTable(dw[0]);
    }).catch(function (e) {
      if (mine !== visit) return;
      console.error(e);
      hits = [];
      $('result_count').textContent = '';
      showError($('results'), 'The drug list');
    });
  }

  var COLS = [['Product', 'name'], ['Ingredients', 'ingredients'], ['Type', 'type'],
              ['Status', 'market'], ['Labeler', 'labeler'], ['Form', 'form'],
              ['Species', 'species'], ['Application', 'application']];

  function cellText(d, col, i) {
    if (col === 'type') return d.types[d.type[i]];
    if (col === 'market') return d.markets[d.market[i]];
    return d[col][i];
  }

  function sorted(d) {
    if (!table.sort) return hits;
    var col = table.sort, dir = table.desc ? -1 : 1;
    return hits.slice().sort(function (a, b) {
      var x = cellText(d, col, a), y = cellText(d, col, b);
      if (typeof x === 'string') { x = x.toLowerCase(); y = y.toLowerCase(); }
      return x < y ? -dir : x > y ? dir : 0;
    });
  }

  function rowElement(d, i) {
    var tr = document.createElement('tr');
    COLS.forEach(function (c) {
      var td = document.createElement('td');
      if (c[1] === 'name') {
        var a = document.createElement('a');
        a.className = 'row-open';
        a.href = drugHash(d.id[i]);
        a.textContent = d.name[i];
        td.append(a);
      } else if (c[1] === 'type') td.innerHTML = d.typeHtml[d.type[i]];
      else if (c[1] === 'market') td.innerHTML = d.statusHtml[d.status[i]];
      else {
        td.textContent = d[c[1]][i];
        td.dataset.label = c[0];
      }
      tr.append(td);
    });
    tr.addEventListener('click', function (e) {
      if (e.target.closest('a') || String(getSelection())) return;
      location.hash = drugHash(d.id[i]);
    });
    return tr;
  }

  function drawTable(d) {
    var box = $('results');
    if (!hits.length) { box.textContent = 'No products match those filters.'; return; }
    var pages = Math.ceil(hits.length / table.size);
    table.page = Math.min(table.page, pages - 1);
    var start = table.page * table.size;
    var rows = sorted(d).slice(start, start + table.size);

    var t = document.createElement('table');
    t.className = 'res-tbl';
    var head = t.createTHead().insertRow();
    COLS.forEach(function (c) {
      var th = document.createElement('th');
      th.scope = 'col';
      if (table.sort === c[1]) th.setAttribute('aria-sort', table.desc ? 'descending' : 'ascending');
      var b = document.createElement('button');
      b.type = 'button';
      b.textContent = c[0];
      b.onclick = function () {
        table.desc = table.sort === c[1] && !table.desc;
        table.sort = c[1];
        table.page = 0;
        drawTable(d);
      };
      th.append(b);
      head.append(th);
    });
    var body = t.createTBody();
    rows.forEach(function (i) { body.append(rowElement(d, i)); });

    var pager = document.createElement('div');
    pager.className = 'pager';
    pager.innerHTML = '<span>' + (start + 1) + '–' + (start + rows.length) + ' of ' +
      hits.length.toLocaleString('en-US') + ' · Show <select class="form-select form-select-sm" ' +
      'aria-label="Rows per page">' + [10, 25, 50, 100].map(function (n) {
        return '<option' + (n === table.size ? ' selected' : '') + '>' + n + '</option>';
      }).join('') + '</select></span><span><button type="button" class="btn btn-sm btn-outline-secondary">' +
      'Previous</button> Page ' + (table.page + 1) + ' of ' + pages +
      ' <button type="button" class="btn btn-sm btn-outline-secondary">Next</button></span>';
    pager.querySelector('select').onchange = function () {
      table.size = Number(this.value); table.page = 0; drawTable(d);
    };
    var btn = pager.querySelectorAll('button');
    btn[0].disabled = table.page === 0;
    btn[1].disabled = table.page >= pages - 1;
    btn[0].onclick = function () { table.page--; drawTable(d); box.scrollIntoView(); };
    btn[1].onclick = function () { table.page++; drawTable(d); box.scrollIntoView(); };
    box.replaceChildren(t, pager);
  }

  function openDrug(id) {
    var mine = visit, el = $('detail');
    $('back_results').href = resultsHash();
    document.title = 'Green Book Drug Finder';
    el.innerHTML = '<div class="loading">Loading…</div>';
    window.scrollTo(0, 0);
    loadDrug(id).then(function (p) {
      if (mine !== visit) return;
      renderDrug(el, p, state.species, new Date());
      document.title = p.name + ' · Green Book Drug Finder';
    }).catch(function (e) {
      if (mine !== visit) return;
      console.error(e);
      showError(el, 'This drug page');
    });
  }

  // -- controls -------------------------------------------------------------

  function changed() {
    table.page = 0; table.sort = null; table.scroll = 0;
    history.replaceState(null, '', resultsHash());
    update();
  }

  var timer;
  $('query').addEventListener('input', function () {
    clearTimeout(timer);
    timer = setTimeout(function () {
      if (current !== 'results') return;
      state.query = $('query').value;
      changed();
    }, 120);
  });
  $('query').addEventListener('keydown', function (e) {
    if (e.key === 'Enter' && !e.isComposing) this.blur();     // closes a phone's keyboard
  });
  $('species_sel').onchange = function () { state.species = this.value; changed(); };
  $('deep').onchange = function () { state.deep = this.checked; changed(); };
  $('withdrawn').onchange = function () { state.withdrawn = this.checked; changed(); };
  boxes.forEach(function (b) {
    b.onchange = function () {
      state.cats = boxes.filter(function (x) { return x.checked; })
        .map(function (x) { return x.value; });
      changed();
    };
  });

  $('home_form').addEventListener('submit', function (e) {
    e.preventDefault();
    var q = $('home_query').value.trim();
    location.hash = '#/results' + (q ? '?' + new URLSearchParams({ q: q }) : '');
  });
  if ($('show_update')) $('show_update').onclick = function () { $('update_dialog').showModal(); };
  $('update_dialog').addEventListener('click', function (e) { if (e.target === this) this.close(); });

  if ('scrollRestoration' in history) history.scrollRestoration = 'manual';
  window.addEventListener('hashchange', route);
  route();

  // For web/tests/compare.html.
  window.GB = { search: search, renderDrug: renderDrug, rowElement: rowElement,
                loadIndex: loadIndex, loadWide: loadWide, loadDrug: loadDrug };
})();
