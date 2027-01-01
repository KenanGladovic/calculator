// Eksamensberegner: formler (KaTeX), øvetilstand, kopiér-knap og notesøgning.
(function () {
  var katexOptions = {
    delimiters: [
      { left: "$$", right: "$$", display: true },
      { left: "\\[", right: "\\]", display: true },
      { left: "\\(", right: "\\)", display: false },
      { left: "$", right: "$", display: false }
    ],
    throwOnError: false
  };

  function typeset(el) {
    if (window.renderMathInElement && el) window.renderMathInElement(el, katexOptions);
  }

  function practiceOn() { return document.body.classList.contains("practice"); }

  // Øvetilstand: vis ét trin ad gangen og skjul svaret, til alle trin er vist.
  function setupSteps(root) {
    root.querySelectorAll(".result").forEach(function (res) {
      var items = res.querySelectorAll(".steps > li");
      var btn = res.querySelector(".next-step");
      var shown = practiceOn() ? Math.min(1, items.length) : items.length;
      function apply() {
        items.forEach(function (li, i) { li.hidden = i >= shown; });
        var done = shown >= items.length;
        var paper = res.closest(".paper") || res;
        paper.classList.toggle("answer-hidden", !done);
        if (btn) btn.hidden = done || !practiceOn();
      }
      if (btn) btn.onclick = function () { shown += 1; apply(); };
      apply();
    });
  }

  $(document).on("shiny:value", function (e) {
    setTimeout(function () {
      var el = document.getElementById(e.name);
      if (el) { syncPractice(el); typeset(el); setupSteps(el); }
    }, 20);
  });

  document.addEventListener("DOMContentLoaded", function () {
    typeset(document.body);
  });

  // Kontakten står i hvert resultat, men tilstanden gælder hele appen: alle kontakter sættes ens
  function syncPractice(root) {
    root.querySelectorAll(".practice-cb").forEach(function (cb) { cb.checked = practiceOn(); });
  }
  $(document).on("change", ".practice-cb", function () {
    document.body.classList.toggle("practice", this.checked);
    syncPractice(document.body);
    setupSteps(document.body);
  });

  // Luk åbne dropdowns og (på smal skærm) den sammenfoldede menu
  function closeMenus() {
    document.querySelectorAll(".navbar .dropdown-toggle.show, .navbar .dropdown-toggle[aria-expanded='true']").forEach(function (t) {
      if (window.bootstrap && bootstrap.Dropdown) bootstrap.Dropdown.getOrCreateInstance(t).hide();
      t.classList.remove("show"); t.setAttribute("aria-expanded", "false");
    });
    document.querySelectorAll(".navbar .dropdown-menu.show").forEach(function (m) { m.classList.remove("show"); });
    var col = document.querySelector(".navbar .navbar-collapse.show");
    if (col && window.bootstrap && bootstrap.Collapse) bootstrap.Collapse.getOrCreateInstance(col, { toggle: false }).hide();
  }

  // Startsiden: links går til en side i menuen (og evt. en underfane, fx "integral").
  function goTo(page, tab) {
    var link = document.querySelector('.navbar a[data-value="' + page + '"]');
    if (!link) return;
    // Klik på menupunktet (Bootstraps Tab-API virker ikke på punkter inde i en dropdown),
    // og luk bagefter den dropdown, som klikket efterlader åben.
    link.click();
    closeMenus();
    setTimeout(closeMenus, 0);
    window.scrollTo(0, 0);
    if (tab) setTimeout(function () {
      var sub = document.querySelector('.tab-pane.active a[data-value="' + tab + '"]');
      if (sub) sub.click();
    }, 50);
  }
  $(document).on("click", ".guide-link, .chap-link, .chap-title-link", function (e) {
    e.preventDefault();
    goTo(this.dataset.goto, this.dataset.tab);
  });

  // Søgning: med tekst i feltet vises træf i stedet for kapitelkortene.
  function filterStart(input) {
    var page = input.closest(".start-find");
    var words = input.value.toLowerCase().trim().split(/\s+/).filter(Boolean);
    var searching = words.length > 0;
    var hits = 0, firstDone = false;
    page.querySelectorAll(".start-result").forEach(function (li) {
      var ok = searching && words.every(function (w) { return li.dataset.search.indexOf(w) >= 0; });
      li.hidden = !ok;
      // Første træf, der kan åbnes, fremhæves: det er det, Enter åbner
      var first = ok && !firstDone && !li.classList.contains("planned");
      li.classList.toggle("first-hit", first);
      if (first) firstDone = true;
      if (ok) hits += 1;
    });
    page.querySelector(".chapter-area").hidden = searching;
    page.querySelector(".start-empty").hidden = !searching || hits > 0;
  }
  $(document).on("input", ".start-search-input", function () { filterStart(this); });
  $(document).on("keydown", ".start-search-input", function (e) {
    if (e.key === "Enter") {
      e.preventDefault();
      var first = this.closest(".start-find").querySelector(".start-result:not([hidden]) a");
      if (first) first.click();
    } else if (e.key === "Escape") {
      this.value = "";
      filterStart(this);
    }
  });

  // Tegn kopieret fra PDF eller web (−, ×, ≤, ², ∼ …) rettes til tastaturets tegn i selve feltet.
  // Kører i capture-fasen, så Shiny får den rettede værdi. Samme liste som MATH_CHARS i R/utils_input.R.
  var MATH_CHARS = { "−": "-", "–": "-", "—": "-", "×": "*", "·": "*", "⋅": "*",
                     "≤": "<=", "≥": ">=", "≠": "!=", "²": "^2", "³": "^3",
                     "∼": "~", " ": " ", "⌈": "ceiling(", "⌉": ")", "⌊": "floor(", "⌋": ")" };
  var MATH_RE = /[−–—×·⋅≤≥≠²³∼ ⌈⌉⌊⌋]/g;
  document.addEventListener("input", function (e) {
    var el = e.target;
    if (!el || !(el.tagName === "TEXTAREA" || (el.tagName === "INPUT" && el.type === "text"))) return;
    if (el.classList.contains("start-search-input") || !MATH_RE.test(el.value)) return;
    MATH_RE.lastIndex = 0;
    var pos = el.selectionStart, before = el.value.slice(0, pos);
    var fix = function (s) { return s.replace(MATH_RE, function (c) { return MATH_CHARS[c]; }); };
    el.value = fix(el.value);
    var p = fix(before).length;
    el.setSelectionRange(p, p);
  }, true);

  // Spørgsmålsrækker: forled og eksempel skifter med typen, og et felt vises kun når typen bruger det
  function updateQRow(sel) {
    var o = sel.options[sel.selectedIndex], row = sel.closest(".q-row");
    if (!o || !row) return;
    var fa = row.querySelector('[data-field="a"]'), fb = row.querySelector('[data-field="b"]');
    fa.hidden = !o.dataset.pa;
    fa.querySelector(".q-pre").textContent = o.dataset.pa;
    fa.querySelector("input").placeholder = o.dataset.pha;
    fb.hidden = !o.dataset.pb;
    fb.querySelector(".q-pre").textContent = o.dataset.pb;
    fb.querySelector("input").placeholder = o.dataset.phb;
  }
  $(document).on("change", ".q-type", function () { updateQRow(this); });

  // Intervallets tegn (≤ / <) skifter ved klik i stedet for at åbne en liste.
  // Med tastaturet virker den almindelige select stadig (piletaster).
  $(document).on("mousedown", ".interval-row select", function (e) {
    e.preventDefault();
    this.value = this.value === "le" ? "lt" : "le";
    $(this).trigger("change");
    this.focus();
  });

  // Knappen "Tegn plot" skifter tekst. Selve visningen styres af Shiny (antal klik ulige = vist).
  $(document).on("click", ".plot-toggle", function () {
    var on = this.classList.toggle("on");
    this.textContent = on ? "Hide plot" : "Draw plot";
  });

  $(document).on("click", ".copy-code", function () {
    var btn = this;
    var text = btn.parentNode.querySelector("pre").innerText;
    var done = function () { btn.textContent = "Copied"; setTimeout(function () { btn.textContent = "Copy"; }, 1200); };
    if (navigator.clipboard) navigator.clipboard.writeText(text).then(done);
  });

  // Noter: ét kapitel ad gangen. Under søgning vises alle kapitler med træf.
  function showNotes(box) {
    var searching = box.dataset.searching === "1";
    var active = box.dataset.chapter || "1";
    box.querySelectorAll(".note-chapter-block").forEach(function (b) {
      var hits = b.querySelectorAll(".note:not([hidden])").length;
      b.hidden = searching ? hits === 0 : b.dataset.chapter !== active;
    });
    box.querySelectorAll(".toc-chapter").forEach(function (c) {
      var open = searching || c.dataset.chapter === active;
      c.classList.toggle("active", !searching && c.dataset.chapter === active);
      c.querySelector(".toc-sections").hidden = !open;
      var any = false;
      c.querySelectorAll(".toc-section").forEach(function (a) {
        var note = box.querySelector('.note[data-note="' + a.dataset.note + '"]');
        var hit = note && !note.hidden;
        a.parentNode.hidden = !hit;
        if (hit) any = true;
      });
      c.hidden = searching && !any;
    });
  }

  function filterNotes(msg) {
    var box = document.getElementById(msg.container);
    if (!box) return;
    box.querySelectorAll(".note").forEach(function (n) {
      n.hidden = !(msg.all || msg.ids.indexOf(n.dataset.note) >= 0);
    });
    box.dataset.searching = msg.all ? "0" : "1";
    showNotes(box);
  }

  $(document).on("click", ".toc-chapter-link", function () {
    var box = this.closest(".notes-layout");
    box.dataset.chapter = this.dataset.chapter;
    showNotes(box);
    window.scrollTo(0, 0);
  });

  $(document).on("click", ".toc-section", function (e) {
    e.preventDefault();
    var box = this.closest(".notes-layout");
    if (box.dataset.searching !== "1") {
      box.dataset.chapter = this.closest(".toc-chapter").dataset.chapter;
      showNotes(box);
    }
    var note = box.querySelector('.note[data-note="' + this.dataset.note + '"]');
    if (note) note.scrollIntoView({ block: "start" });
  });

  document.addEventListener("DOMContentLoaded", function () {
    document.querySelectorAll(".notes-layout").forEach(showNotes);
  });
  if (window.Shiny && Shiny.addCustomMessageHandler) {
    Shiny.addCustomMessageHandler("filter-notes", filterNotes);
  } else {
    $(document).on("shiny:connected", function () { Shiny.addCustomMessageHandler("filter-notes", filterNotes); });
  }

  // Multiple choice: "Insert" sætter et eksempel ind som ny linje nederst i feltet og sletter intet
  $(document).on("click", ".mc-insert", function () {
    var ta = document.getElementById(this.dataset.target);
    if (!ta) return;
    var cur = ta.value.replace(/\s+$/, "");
    ta.value = cur ? cur + "\n" + this.dataset.text : this.dataset.text;
    $(ta).trigger("change");
    ta.focus();
  });

  // Link til et noteafsnit på samme side: åbn "Formulas and definitions" og rul til afsnittet
  $(document).on("click", ".note-jump", function (e) {
    e.preventDefault();
    var page = this.closest(".tab-pane") || document;
    var note = page.querySelector('.formulas .note[data-note="' + this.dataset.note + '"]');
    if (!note) return;
    note.closest("details").open = true;
    note.scrollIntoView({ block: "start" });
  });

  // Eksamenssæt: "Gå til siden" og "Udfyld siden for mig" ------------------------------------
  function sleep(ms) { return new Promise(function (r) { setTimeout(r, ms); }); }

  window.exGoto = function (page) {
    var a = document.querySelector('a[data-value="' + page + '"]');
    if (a) { a.click(); window.scrollTo(0, 0); }
    document.querySelectorAll(".dropdown-menu.show, .dropdown-toggle.show").forEach(function (e) { e.classList.remove("show"); });
  };

  // Sæt ét felt: valgliste (selectize eller almindelig), radioknapper, afkrydsning eller tekst
  function setField(id, value) {
    var el = document.getElementById(id);
    if (!el) return false;
    if (el.selectize) { el.selectize.setValue(value); return true; }
    if (el.classList.contains("shiny-input-radiogroup")) {
      var r = el.querySelector('input[value="' + value + '"]');
      if (r) { r.checked = true; $(r).trigger("change"); }
      return true;
    }
    if (el.type === "checkbox") { el.checked = value === "TRUE" || value === "true"; $(el).trigger("change"); return true; }
    el.value = value;
    el.dispatchEvent(new Event("input", { bubbles: true }));
    $(el).trigger("change");
    return true;
  }

  window.exFill = async function (btn) {
    var spec = JSON.parse(btn.dataset.spec);
    exGoto(spec.page);
    await sleep(500);
    if (spec.tab) { var tab = document.querySelector('a[data-value="' + spec.tab + '"]'); if (tab) tab.click(); await sleep(300); }
    // Nulstil sidens tekstfelter til eksemplerne, så intet fra en tidligere udfyldning bliver stående
    var pane = document.querySelector('.tab-pane[data-value="' + spec.page + '"]');
    if (pane) pane.querySelectorAll('input[type="text"], textarea').forEach(function (el) {
      if (el.id && !el.closest(".q-row, .fact-row") && el.value !== el.defaultValue) setField(el.id, el.defaultValue);
    });
    // Felterne i rækkefølge. Et felt, der først findes, når en valgliste er sat, ventes der på
    for (var i = 0; i < spec.fields.length; i++) {
      var f = spec.fields[i];
      for (var t = 0; t < 10 && !document.getElementById(f.id); t++) await sleep(200);
      var el = document.getElementById(f.id);
      var isChoice = el && (el.tagName === "SELECT" || el.classList.contains("shiny-input-radiogroup"));
      // Felter efter en valgliste, der allerede findes, kan blive tegnet om, når valget skifter (fx har Exponential
      // og Poisson begge par_lambda). Så skal der ventes, til de gamle er væk, ellers overskrives værdien igen
      var prefix = f.id.replace(/dist$/, "");
      var later = isChoice && el.tagName === "SELECT" && el.value !== f.value && prefix !== f.id ?
        spec.fields.slice(i + 1).filter(function (g) { return g.id.indexOf(prefix) === 0; })
          .map(function (g) { return document.getElementById(g.id); })
          .filter(function (o) { return o && o.closest(".shiny-html-output"); }) : [];
      setField(f.id, f.value);
      // Et udfyldt felt i en lukket sektion (fx Parameter in the table) skal kunne ses: åbn sektionen
      var sec = el && el.closest("details.input-section");
      if (sec && f.value !== "") sec.open = true;
      if (isChoice) await sleep(400);
      for (var w0 = 0; w0 < 10 && later.some(function (o) { return o.isConnected; }); w0++) await sleep(200);
    }
    // Rækker (spørgsmål eller oplysninger): fjern de gamle, og tilføj de nye én ad gangen
    var R = spec.rows;
    if (R) {
      var box = document.getElementById(R.container);
      if (box) box.querySelectorAll(R.row + " .fact-rm").forEach(function (b) { b.click(); });
      await sleep(400);
      for (var k = 0; k < R.items.length; k++) {
        var it = R.items[k];
        document.getElementById(R.add).click();
        for (var w = 0; w < 20; w++) {
          await sleep(150);
          box = document.getElementById(R.container);
          if (box && box.querySelectorAll(R.row).length >= k + 1) break;
        }
        var rows = box.querySelectorAll(R.row);
        var row = rows[rows.length - 1];
        var sel = row.querySelector("select");
        sel.value = it.type;
        $(sel).trigger("change");
        await sleep(150);
        var inputs = row.querySelectorAll('input[type="text"]');
        var a = row.querySelector('[data-field="a"] input') || inputs[0];
        var b = row.querySelector('[data-field="b"] input');
        if (a && it.a !== "") setField(a.id, it.a);
        if (b && it.b !== "") setField(b.id, it.b);
        await sleep(150);
      }
    }
    window.scrollTo(0, 0);
  };
})();

// Menulinjen tilpasses skærmens bredde (Kenan, 16.11.2026). Er der ikke plads til alt på én linje, gøres menuen
// tættere i trin, indtil den passer: 1 mindre luft, 2 "Course problems" → "Problems", 3 forkortede kapitelnavne
// ("1 Prob."), 4 kapitlerne kun med nummer. Det fulde navn står som tooltip.
// I hamburger-menuen (smal skærm) bruges trin 0.
(function () {
  var MAX = 4;
  var nav = function () { return document.querySelector(".navbar .navbar-nav"); };

  // Lang og kort udgave af en tekst: <span class="nav-long">…</span><span class="nav-short">…</span>
  function shorten(el, long, short, level) {
    el.textContent = "";
    var a = document.createElement("span"); a.className = "nav-long"; a.dataset.fit = level; a.textContent = long;
    var b = document.createElement("span"); b.className = "nav-short"; b.dataset.fit = level; b.textContent = short;
    el.appendChild(a); el.appendChild(b);
  }

  // "Probability" → "Proba.", "Two variables" → "Two var."; navne på højst 7 tegn bliver stående
  function abbrev(s) {
    if (s.length <= 7) return s;
    var w = s.split(" ");
    if (w.length > 1) return w[0] + " " + (w[1].length > 4 ? w[1].slice(0, 3) + "." : w[1]);
    return s.slice(0, 5) + ".";
  }

  function prepare() {
    var ul = nav();
    if (!ul || ul.dataset.fitReady) return !!ul;
    ul.dataset.fitReady = "1";
    ul.querySelectorAll(":scope > li > .nav-link").forEach(function (a) {
      var t = a.firstChild;
      if (!t || t.nodeType !== 3) return;
      var txt = t.textContent.trim();
      var m = txt.match(/^(\d+)\s+(.+)$/);
      if (m) {
        // "1 Sandsynlighed": nummeret bliver stående, navnet kan skjules
        a.title = txt;
        var name = document.createElement("span"); name.className = "nav-name";
        shorten(name, " " + m[2], " " + abbrev(m[2]), 3);
        a.replaceChild(document.createTextNode(m[1]), t);
        a.insertBefore(name, a.childNodes[1] || null);
      } else if (txt === "Course problems") {
        a.title = txt;
        var s = document.createElement("span");
        a.replaceChild(s, t);
        shorten(s, "Course problems", "Problems", 2);
      }
    });
    return true;
  }

  // Står alle menupunkter på samme linje?
  function oneRow() {
    var ul = nav();
    var items = Array.from(ul.querySelectorAll(":scope > li"));
    var mid = function (el) { var r = el.getBoundingClientRect(); return (r.top + r.bottom) / 2; };
    var y0 = mid(items[0]);
    return items.every(function (el) { return Math.abs(mid(el) - y0) < 8; });
  }

  function setLevel(k) {
    for (var i = 1; i <= MAX; i++) document.body.classList.toggle("nav-fit-" + i, i <= k);
  }

  function fit() {
    if (!prepare()) return;
    setLevel(0);
    var toggler = document.querySelector(".navbar .navbar-toggler");
    if (toggler && getComputedStyle(toggler).display !== "none") return;
    for (var k = 1; k <= MAX && !oneRow(); k++) setLevel(k);
  }

  var pending = false;
  function schedule() {
    if (pending) return;
    pending = true;
    requestAnimationFrame(function () { pending = false; fit(); });
  }
  document.addEventListener("DOMContentLoaded", schedule);
  window.addEventListener("load", schedule);
  window.addEventListener("resize", schedule);
  $(document).on("shiny:connected", schedule);
})();
