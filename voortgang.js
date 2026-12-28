// Voortgang bijhouden: hoofdstukken afvinken.
//
// Er zijn twee vinkjes per genummerd hoofdstuk: "af", en daarna "herkauwd"
// (opnieuw bekeken voor de toets). Ze staan op de pagina van het hoofdstuk
// (naast de titel en onderaan) en in de studieplanner.
//
// De studieplanner (planning.qmd, <table id="planning-tabel">) krijgt kolommen
// "Af" en "🐮" (herkauwd). Die worden gevuld op basis van de tekst in Inhoud:
//   - H12: een vakje in beide kolommen, bij het eerste hoorcollege over H12;
//   - H10 t/m H18: hoeveel er af en herkauwd zijn;
//   - [Rstudio installeren]: een losse taak, alleen in "Af", telt niet mee in de
//     tellers. Staat er direct "(H1)" achter, dan linkt de taak naar H1;
//   - Basiswiskunde: staat altijd op af (ook de kleur van de regel), telt niet mee;
// Een regel kleurt mee als alle hoofdstukken die erin staan af zijn (behalve
// toetsen en deadlines).
//
// Welk nummer bij welke pagina hoort komt uit de zijbalk, dus bij hernummeren
// hoeft hier niets te veranderen. Alles staat in localStorage: alleen in de
// browser van de student zelf, er gaat niets naar een server.
(function () {
  "use strict";

  var KEY = "bms-voortgang";
  var kanOpslaan = true;

  // h: hoofdstukken die af zijn (op bestandsnaam) en taken ("taak:naam"),
  // t: hoofdstukken die herkauwd zijn (tweede keer),
  // groep: gekozen werkgroep ("" = nog niet gekozen)
  function lees() {
    var s = null;
    try { s = JSON.parse(localStorage.getItem(KEY)); } catch (e) { /* leeg of geblokkeerd */ }
    s = s && typeof s === "object" ? s : {};
    return { h: s.h || {}, t: s.t || {}, groep: s.groep || "" };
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

  // De eerste pagina van het deel Basiswiskunde, herkend aan de naam in de zijbalk
  function wiskundeUrl() {
    var url = "";
    document.querySelectorAll("#quarto-sidebar .sidebar-item-section").forEach(function (deel) {
      var naam = deel.querySelector(":scope > .sidebar-item-container .menu-text");
      var a = deel.querySelector("ul a.sidebar-link[href]");
      if (naam && a && /^Basiswiskunde/.test(naam.textContent.trim())) url = a.href;
    });
    return url;
  }

  function klaar(p) { return !!staat.h[p]; }
  function wissel(p, veld) {
    staat = lees();
    if (staat[veld][p]) delete staat[veld][p]; else staat[veld][p] = 1;
    if (!staat.h[p]) delete staat.t[p];  // niet af, dus ook niet herkauwd
    bewaar();
    ververs();
  }

  // -- knoppen naast de titel en onderaan een hoofdstuk ----------------------
  function hoofdstukKnoppen() {
    var main = document.querySelector("main#quarto-document-content");
    var titel = main && main.querySelector("h1.title");
    if (!titel) return null;
    var hier = pad(location.href);
    var num = titel.querySelector(".chapter-number");
    if (!num || !/^\d+$/.test(num.textContent.trim())) return null;
    var naam = "H" + num.textContent.trim();

    var vak = el("div", "voortgang-hoofdstuk");
    var knoppen = [el("button", "voortgang-knop voortgang-knop-titel"), el("button", "voortgang-knop")];
    var link = el("a", "", "Naar de studieplanner");
    var planning = document.querySelector('#quarto-sidebar a[href$="planning.html"]');
    var herkauw = el("button", "voortgang-knop");
    herkauw.type = "button";
    herkauw.title = "Vink dit pas aan als je het hoofdstuk opnieuw hebt bekeken voor de toets";
    herkauw.addEventListener("click", function () { wissel(hier, "t"); });
    vak.appendChild(knoppen[1]);
    vak.appendChild(herkauw);
    if (planning) { link.href = planning.href; vak.appendChild(link); }

    var noten = main.querySelector(":scope > .footnotes-end-of-document, :scope > #quarto-appendix");
    main.insertBefore(vak, noten);

    // Naast de h1, niet erin: anders hoort de knop bij de titel zelf
    titel.parentNode.classList.add("voortgang-titel");
    var rechts = el("div", "voortgang-rechts");
    rechts.appendChild(knoppen[0]);
    if (planning) {
      var icoon = el("a", "voortgang-icoon");
      icoon.href = planning.href;
      icoon.title = "Naar de studieplanner";
      icoon.setAttribute("aria-label", icoon.title);
      icoon.appendChild(el("i", "bi bi-calendar-check"));
      rechts.appendChild(icoon);
    }
    titel.insertAdjacentElement("afterend", rechts);

    function teken() {
      var af = klaar(hier), herkauwd = !!staat.t[hier];
      herkauw.hidden = !af;
      herkauw.textContent = herkauwd ? "✓ " + naam + " herkauwd" : naam + " herkauwd?";
      herkauw.setAttribute("aria-pressed", herkauwd);
      knoppen.forEach(function (knop) {
        knop.textContent = af ? "✓ " + naam + " afgerond" : naam + " afvinken";
        knop.setAttribute("aria-pressed", af);
      });
    }
    knoppen.forEach(function (knop) {
      knop.type = "button";
      knop.addEventListener("click", function () { wissel(hier, "h"); });
    });
    return teken;
  }

  // -- studieplanner ---------------------------------------------------------
  function planningTabel() {
    var tabel = document.getElementById("planning-tabel");
    if (!tabel) return null;
    var hfst = hoofdstukken(), wiskUrl = wiskundeUrl();

    [["Af", "Af: gelezen en opgaven gemaakt"], ["🐮", "Herkauwd: opnieuw bekeken voor de toets"]].forEach(function (k) {
      var th = el("th", "voortgang-kolom");
      var kop = el("span", "voortgang-kop", k[0]);
      kop.dataset.uitleg = k[1];  // verschijnt direct bij aanwijzen of aantikken (css)
      kop.tabIndex = 0;
      kop.setAttribute("aria-label", k[1]);
      if (k[0] === "🐮") kop.classList.add("voortgang-koe");
      th.appendChild(kop);
      tabel.querySelector("thead tr").appendChild(th);
    });

    // Maakt links van de hoofdstuknummers, en geeft terug wat er in de cel staat
    function lijst(cel) {
      var tekst = cel.textContent, uit = [], vorige = 0, m;
      var re = /\[([^\]]+)\](?: \(H(\d+)\))?|H(\d+)(?: t\/m H(\d+))?|Basiswiskunde/g;
      cel.textContent = "";
      function link(t, naar) {
        var a = el(naar ? "a" : "span", "", t);
        if (naar) { a.href = naar.url; if (naar.titel) a.title = naar.titel; }
        cel.appendChild(a);
      }
      while ((m = re.exec(tekst))) {
        cel.appendChild(document.createTextNode(tekst.slice(vorige, m.index)));
        vorige = re.lastIndex;
        if (m[1]) {
          link(m[1], hfst[m[2]]);
          uit.push({ soort: "taak", naam: m[1], titel: m[1], paden: ["taak:" + m[1]] });
        } else if (m[4]) {
          link(m[0]);
          var paden = [];
          for (var i = +m[3]; i <= +m[4]; i++) if (hfst[i]) paden.push(hfst[i].pad);
          if (paden.length) uit.push({ soort: "reeks", naam: m[0], titel: m[0], paden: paden });
        } else if (m[3]) {
          link(m[0], hfst[m[3]]);
          if (hfst[m[3]]) uit.push({ soort: "hoofdstuk", naam: m[0], titel: m[0] + " " + hfst[m[3]].titel, paden: [hfst[m[3]].pad] });
        } else {
          link(m[0], wiskUrl && { url: wiskUrl });
          uit.push({ soort: "wiskunde", naam: m[0], titel: m[0], paden: [] });
        }
      }
      cel.appendChild(document.createTextNode(tekst.slice(vorige)));
      return uit;
    }

    // Een vakje in de kolom "h" (af) of "t" (herkauwd)
    function vakje(item, veld) {
      var regel = el("span", "voortgang-regel");
      if (veld === "h" && item.soort === "hoofdstuk") regel.appendChild(el("span", "voortgang-naam", item.naam));
      var los = item.soort === "hoofdstuk" || (item.soort === "taak" && veld === "h");
      var v = { regel: regel, item: item, veld: veld, los: los, node: el(los ? "button" : "span", los ? "voortgang-vink" : "voortgang-stand") };
      if (los) {
        v.node.type = "button";
        v.node.addEventListener("click", function () { wissel(item.paden[0], veld); });
      } else if (item.soort === "wiskunde" && veld === "h") {
        v.node.className = "voortgang-vink af";
        v.node.textContent = "✓";
        v.node.title = "Basiswiskunde: we gaan ervan uit dat je dit beheerst";
      }
      regel.appendChild(v.node);
      return v;
    }

    var weken = [], vakjes = [], gezien = {}, alles = [];
    // Hoofdstukken met een eigen hoorcollege krijgen hun vakjes op die regel
    function isHC(tr) { return tr.cells[3].textContent.trim() === "Hoorcollege"; }
    var inHC = {};
    tabel.querySelectorAll("tr[data-id]").forEach(function (tr) {
      if (isHC(tr)) (tr.querySelector(".planning-inhoud").textContent.match(/H\d+/g) || []).forEach(function (h) { inHC[h] = true; });
    });
    tabel.querySelectorAll("tbody").forEach(function (tb) {
      var kop = tb.querySelector(".planning-week th");
      kop.colSpan += 2;
      var week = { tb: tb, teller: el("span", "voortgang-teller"), rijen: [], stof: [] };
      kop.appendChild(week.teller);
      tb.querySelectorAll("tr[data-id]").forEach(function (tr) {
        var groep = tr.dataset.groep, belangrijk = tr.classList.contains("planning-belangrijk");
        var items = lijst(tr.querySelector(".planning-inhoud"));
        var cellen = { h: el("td", "voortgang-kolom"), t: el("td", "voortgang-kolom") };
        cellen.h.dataset.kop = "Af";
        cellen.t.dataset.kop = "🐮";
        items.forEach(function (item) {
          // Reeksen zijn herhaling voor de toets, en tellen niet als stof van die week
          if (item.soort === "hoofdstuk") [week.stof, alles].forEach(function (s) {
            if (s.indexOf(item.paden[0]) === -1) s.push(item.paden[0]);
          });
          // De vakjes staan alleen waar iets voor het eerst voorkomt (en bij de
          // toets), niet bij elk werkcollege en elke zelfstudie opnieuw
          if (!belangrijk && (gezien[item.naam + "|"] || gezien[item.naam + "|" + groep])) return;
          if (item.soort === "hoofdstuk" && inHC[item.naam] && !isHC(tr)) return;
          gezien[item.naam + "|" + groep] = true;
          ["h", "t"].forEach(function (veld) {
            if (veld === "t" && (item.soort === "taak" || item.soort === "wiskunde")) return;
            var v = vakje(item, veld);
            cellen[veld].appendChild(v.regel);
            vakjes.push(v);
          });
        });
        tr.appendChild(cellen.h);
        tr.appendChild(cellen.t);
        week.rijen.push({
          tr: tr, groep: groep, belangrijk: belangrijk, items: items
        });
      });
      weken.push(week);
    });

    // balk boven de tabel: groep kiezen en totaal; de wisknop komt eronder
    var balk = el("div", "voortgang-balk");
    var keuze = el("label", "", "Mijn groep: ");
    var select = el("select");
    var groepen = [];
    weken.forEach(function (w) {
      w.rijen.forEach(function (r) { if (r.groep && groepen.indexOf(r.groep) === -1) groepen.push(r.groep); });
    });
    groepen.sort(function (a, b) { return parseInt(a, 10) - parseInt(b, 10); });
    groepen.forEach(function (g) {
      var o = el("option", "", "groep " + g);
      o.value = g;
      select.appendChild(o);
    });
    keuze.appendChild(select);
    var totaal = el("span", "voortgang-totaal");
    totaal.setAttribute("aria-live", "polite");
    var wis = el("button", "voortgang-wis", "Alles wissen");
    wis.type = "button";
    [keuze, totaal].forEach(function (n) { balk.appendChild(n); });
    tabel.parentNode.insertBefore(balk, tabel);
    tabel.insertAdjacentElement("afterend", wis);

    select.addEventListener("change", function () {
      staat = lees();
      staat.groep = select.value;
      bewaar();
      teken();
    });
    wis.addEventListener("click", function () {
      if (!window.confirm("Weet je zeker dat je al je vinkjes wilt wissen?")) return;
      staat = { h: {}, t: {}, groep: lees().groep };
      bewaar();
      teken();
    });

    function teken() {
      var groep = groepen.indexOf(staat.groep) === -1 ? groepen[0] : staat.groep;  // standaard de eerste groep
      select.value = groep;
      vakjes.forEach(function (v) {
        var n = v.item.paden.filter(function (p) { return !!staat[v.veld][p]; }).length, m = v.item.paden.length;
        if (v.los) {
          var af = n === 1, dicht = v.veld === "t" && !klaar(v.item.paden[0]);
          v.node.textContent = af ? "✓" : "";
          v.node.classList.toggle("af", af);
          v.node.disabled = dicht;
          v.node.setAttribute("aria-pressed", af);
          v.node.setAttribute("aria-label", v.item.titel + (v.veld === "h" ? ": af" : ": herkauwd"));
          v.node.title = dicht ? "Eerst het hoofdstuk zelf afvinken"
            : v.veld === "h" ? (af ? "Af" : "Nog niet af")
            : (af ? "Herkauwd" : "Vink dit pas aan als je het hoofdstuk opnieuw hebt bekeken voor de toets");
        } else if (v.item.soort === "reeks") {
          v.node.textContent = n + "/" + m;
          v.node.classList.toggle("af", n === m);
        }
      });
      weken.forEach(function (w) {
        w.rijen.forEach(function (r) {
          r.tr.hidden = !!(groep && r.groep && r.groep !== groep);
          r.tr.classList.toggle("af", !r.belangrijk && r.items.length > 0 &&
            r.items.every(function (i) { return i.paden.every(klaar); }));
        });
        var n = w.stof.filter(klaar).length, m = w.stof.length;
        w.teller.textContent = !m ? "" : (n === m ? "✓ " : "") + n + "/" + m + (m === 1 ? " hoofdstuk" : " hoofdstukken");
        w.tb.classList.toggle("af", m > 0 && n === m);
      });
      totaal.textContent = kanOpslaan
        ? alles.filter(klaar).length + " van " + alles.length + " hoofdstukken af, " +
          alles.filter(function (p) { return !!staat.t[p]; }).length + " herkauwd"
        : "Je browser slaat je voortgang niet op (privévenster?)";
    }
    return teken;
  }

  var tekenaars = [hoofdstukKnoppen(), planningTabel()].filter(Boolean);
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
