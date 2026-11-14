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
      if (el) { typeset(el); setupSteps(el); }
    }, 20);
  });

  document.addEventListener("DOMContentLoaded", function () {
    typeset(document.body);
  });

  $(document).on("change", "#practice", function () {
    document.body.classList.toggle("practice", this.checked);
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
    this.textContent = on ? "Skjul plot" : "Tegn plot";
  });

  $(document).on("click", ".copy-code", function () {
    var btn = this;
    var text = btn.parentNode.querySelector("pre").innerText;
    var done = function () { btn.textContent = "Kopieret"; setTimeout(function () { btn.textContent = "Kopiér"; }, 1200); };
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
})();
