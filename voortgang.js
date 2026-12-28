// Voortgang bijhouden: hoofdstukken en activiteiten afvinken.
//
// Op elke genummerde hoofdstukpagina komt onderaan een knop "afgerond".
// Op de studieplanning (planning.qmd, <table id="planning-tabel">):
//   - elke regel krijgt een vinkje, en wordt groen als hij af is;
//   - elk hoofdstuknummer (H12) wordt een link, groen als het hoofdstuk af is;
//   - een regel over losse hoofdstukken telt vanzelf als af zodra die
//     hoofdstukken af zijn. Regels met een reeks (H10 t/m H18: responsie,
//     toets) vinkt de student zelf af. Een eigen klik wint altijd.
//
// Welk nummer bij welke pagina hoort komt uit de zijbalk, dus bij hernummeren
// hoeft hier niets te veranderen. Alles staat in localStorage: alleen in de
// browser van de student zelf, er gaat niets naar een server.
(function () {
  "use strict";

  var KEY = "bms-voortgang";
  var kanOpslaan = true;

  // h: afgeronde hoofdstukken (op bestandsnaam), r: regels waarop zelf is
  // geklikt (1 = af, 0 = niet af), groep: gekozen werkgroep ("" = alles)
  function lees() {
    var s = null;
    try { s = JSON.parse(localStorage.getItem(KEY)); } catch (e) { /* leeg of geblokkeerd */ }
    s = s && typeof s === "object" ? s : {};
    return { h: s.h || {}, r: s.r || {}, groep: s.groep || "" };
  }
  var staat = lees();

  function bewaar() {
    try { localStorage.setItem(KEY, JSON.stringify(staat)); }
    catch (e) { kanOpslaan = false; }
  }

  function el(tag, cls, text) {
    var n = document.createElement(tag);
    if (cls) n.className = cls;
    if (text) n.textContent = text;
    return n;
  }

  // "Modellen/zwermen.html": gelijk op de website en in een lokale preview
  function pad(url) {
    return new URL(url, location.href).pathname.split("/").slice(-2).join("/");
  }

  // { "12": { url, titel, pad } }
  function hoofdstukken() {
    var uit = {};
    document.querySelectorAll("#quarto-sidebar a.sidebar-link[href]").forEach(function (a) {
      var num = a.querySelector(".chapter-number");
      if (!num || !/^\d+$/.test(num.textContent.trim())) return;
      var titel = a.querySelector(".chapter-title");
      uit[num.textContent.trim()] = {
        url: a.href, pad: pad(a.href), titel: titel ? titel.textContent.trim() : ""
      };
    });
    return uit;
  }

  // -- knop onderaan een hoofdstuk -------------------------------------------
  function hoofdstukKnop() {
    var main = document.querySelector("main#quarto-document-content");
    var num = main && main.querySelector("h1.title .chapter-number");
    if (!num || !/^\d+$/.test(num.textContent.trim())) return null;
    var naam = "H" + num.textContent.trim();
    var hier = pad(location.href);

    var vak = el("div", "voortgang-hoofdstuk");
    var knop = el("button", "voortgang-knop");
    knop.type = "button";
    var link = el("a", "", "Naar de studieplanning");
    var planning = document.querySelector('#quarto-sidebar a[href$="planning.html"]');
    vak.appendChild(knop);
    if (planning) { link.href = planning.href; vak.appendChild(link); }

    var noten = main.querySelector(":scope > .footnotes-end-of-document, :scope > #quarto-appendix");
    main.insertBefore(vak, noten);

    function teken() {
      var af = !!staat.h[hier];
      knop.textContent = af ? "✓ " + naam + " afgerond" : naam + " afvinken";
      knop.setAttribute("aria-pressed", af);
    }
    knop.addEventListener("click", function () {
      staat = lees();
      if (staat.h[hier]) delete staat.h[hier]; else staat.h[hier] = 1;
      bewaar();
      teken();
    });
    return teken;
  }

  // -- studieplanning --------------------------------------------------------
  function planningTabel() {
    var tabel = document.getElementById("planning-tabel");
    if (!tabel) return null;
    var hfst = hoofdstukken();

    // "H12" en "H10 t/m H18" in de tekst vervangen door labels
    function labels(cel) {
      var tekst = cel.textContent, re = /H(\d+)(?: t\/m H(\d+))?/g, m, vorige = 0;
      var uit = { labels: [], reeks: false };
      cel.textContent = "";
      while ((m = re.exec(tekst))) {
        cel.appendChild(document.createTextNode(tekst.slice(vorige, m.index)));
        vorige = re.lastIndex;
        var van = +m[1], tot = m[2] ? +m[2] : van, paden = [];
        for (var i = van; i <= tot; i++) if (hfst[i]) paden.push(hfst[i].pad);
        if (!paden.length) { cel.appendChild(document.createTextNode(m[0])); continue; }
        var node = el(m[2] ? "span" : "a", "voortgang-label", m[0]);
        if (!m[2]) { node.href = hfst[van].url; node.title = hfst[van].titel; }
        cel.appendChild(node);
        uit.labels.push({ node: node, tekst: m[0], paden: paden });
        if (m[2]) uit.reeks = true;
      }
      cel.appendChild(document.createTextNode(tekst.slice(vorige)));
      return uit;
    }

    tabel.querySelector("thead tr").insertBefore(el("th", "", "Af"), tabel.querySelector("thead th"));
    var weken = [];
    tabel.querySelectorAll("tbody").forEach(function (tb) {
      var kop = tb.querySelector(".planning-week th");
      kop.colSpan += 1;
      var week = { tb: tb, teller: el("span", "voortgang-teller"), rijen: [] };
      kop.appendChild(week.teller);
      tb.querySelectorAll("tr[data-id]").forEach(function (tr) {
        var l = labels(tr.querySelector(".planning-inhoud"));
        var rij = { tr: tr, id: tr.dataset.id, groep: tr.dataset.groep, labels: l.labels, reeks: l.reeks };
        var td = el("td", "planning-vink");
        rij.vink = el("input");
        rij.vink.type = "checkbox";
        rij.vink.setAttribute("aria-label", "Afgerond: " + tr.textContent.replace(/\s+/g, " ").trim());
        td.appendChild(rij.vink);
        tr.insertBefore(td, tr.firstChild);
        rij.vink.addEventListener("change", function () {
          var aan = rij.vink.checked;
          staat = lees();
          if (aan === vanzelf(rij)) delete staat.r[rij.id]; else staat.r[rij.id] = aan ? 1 : 0;
          bewaar();
          teken();
        });
        week.rijen.push(rij);
      });
      weken.push(week);
    });

    function klaar(p) { return !!staat.h[p]; }
    function vanzelf(rij) {
      return !rij.reeks && rij.labels.length > 0 &&
        rij.labels.every(function (l) { return l.paden.every(klaar); });
    }

    // balk boven de tabel: groep kiezen, totaal, wissen
    var balk = el("div", "voortgang-balk");
    var keuze = el("label", "", "Mijn groep: ");
    var select = el("select");
    var groepen = [""];
    weken.forEach(function (w) {
      w.rijen.forEach(function (r) { if (groepen.indexOf(r.groep) === -1) groepen.push(r.groep); });
    });
    groepen.forEach(function (g) {
      var o = el("option", "", g ? "groep " + g : "alle groepen");
      o.value = g;
      select.appendChild(o);
    });
    keuze.appendChild(select);
    var totaal = el("span", "voortgang-totaal");
    totaal.setAttribute("aria-live", "polite");
    var wis = el("button", "voortgang-wis", "Alles wissen");
    wis.type = "button";
    [keuze, totaal, wis].forEach(function (n) { balk.appendChild(n); });
    tabel.parentNode.insertBefore(balk, tabel);

    select.addEventListener("change", function () {
      staat = lees();
      staat.groep = select.value;
      bewaar();
      teken();
    });
    wis.addEventListener("click", function () {
      if (!window.confirm("Weet je zeker dat je al je vinkjes wilt wissen?")) return;
      staat = { h: {}, r: {}, groep: lees().groep };
      bewaar();
      teken();
    });

    function teken() {
      var af = 0, alles = 0;
      var groep = groepen.indexOf(staat.groep) === -1 ? "" : staat.groep;
      select.value = groep;
      weken.forEach(function (w) {
        var n = 0, zichtbaar = 0;
        w.rijen.forEach(function (r) {
          var aan = r.id in staat.r ? !!staat.r[r.id] : vanzelf(r);
          r.vink.checked = aan;
          r.tr.classList.toggle("af", aan);
          r.tr.hidden = !!(groep && r.groep && r.groep !== groep);
          r.labels.forEach(function (l) {
            var k = l.paden.filter(klaar).length, m = l.paden.length;
            l.node.classList.toggle("af", k === m);
            l.node.textContent = (k === m ? "✓ " : "") + l.tekst +
              (m > 1 && k > 0 && k < m ? " (" + k + "/" + m + ")" : "");
          });
          if (!r.tr.hidden) { zichtbaar++; if (aan) n++; }
        });
        w.teller.textContent = n + "/" + zichtbaar;
        w.tb.classList.toggle("af", n === zichtbaar);
        af += n; alles += zichtbaar;
      });
      totaal.textContent = kanOpslaan
        ? af + " van " + alles + " afgerond"
        : "Je browser slaat vinkjes niet op (privévenster?)";
    }
    return teken;
  }

  var tekenaars = [hoofdstukKnop(), planningTabel()].filter(Boolean);
  function ververs() {
    staat = lees();
    tekenaars.forEach(function (f) { f(); });
  }
  if (!tekenaars.length) return;
  ververs();
  // Afgevinkt in een ander tabblad, of terug met de terugknop
  window.addEventListener("storage", function (e) { if (e.key === KEY || e.key === null) ververs(); });
  window.addEventListener("pageshow", function (e) { if (e.persisted) ververs(); });
})();
