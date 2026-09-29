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
