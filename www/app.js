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

  function filterNotes(msg) {
    var box = document.getElementById(msg.container);
    if (!box) return;
    box.querySelectorAll(".note").forEach(function (n) {
      n.hidden = !(msg.all || msg.ids.indexOf(n.dataset.note) >= 0);
    });
    box.querySelectorAll(".note-chapter-block").forEach(function (b) {
      b.hidden = b.querySelectorAll(".note:not([hidden])").length === 0;
    });
  }
  if (window.Shiny && Shiny.addCustomMessageHandler) {
    Shiny.addCustomMessageHandler("filter-notes", filterNotes);
  } else {
    $(document).on("shiny:connected", function () { Shiny.addCustomMessageHandler("filter-notes", filterNotes); });
  }
})();
