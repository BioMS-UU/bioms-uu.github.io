// Voortgang bijhouden: hoofdstukken afvinken.
//
// Per genummerd hoofdstuk zijn er drie vinkjes (ongenummerde hebben er geen):
//   - Gelezen: zelf aan te vinken, op de pagina van het hoofdstuk (naast de
//     titel en onderaan) en in de studieplanner;
//   - Gemaakt: komt vanzelf als alle opgaven van het hoofdstuk zijn afgevinkt.
//     Elke opgave heeft daarvoor een eigen rondje; in de planner kan dit niet;
//   - Herkauwd: opnieuw bekeken voor de toets. In de studieplanner, of op het
//     eindscherm van de quiz onder "Herkauwen" (Modellen/Applets/*_explainer.js).
//
// De studieplanner (planning.qmd, <table id="planning-tabel">) krijgt hiervoor
// drie kolommen, gevuld op basis van de tekst in Inhoud:
//   - H12: de vakjes staan bij het eerste hoorcollege over H12;
//   - H10 t/m H18: hoeveel er gelezen, gemaakt en herkauwd zijn;
//   - [Rstudio installeren]: een losse taak, alleen in de eerste kolom, telt niet
//     mee in de tellers. Staat er direct "(H1)" achter, dan linkt de taak naar H1;
//   - Basiswiskunde: staat altijd op gelezen, telt niet mee.
// Welke opgaven bij een hoofdstuk horen staat in #planning-opgaven (planning.qmd),
// en welke hoofdstukken een herkauw-quiz hebben in #planning-quiz. Bij die laatste
// staat naast het rondje onder 🐮 een link naar de quiz; afvinken kan op beide plekken.
// Een regel kleurt mee als hij klaar is: een hoorcollege als de hoofdstukken
// gelezen zijn, een werkcollege als de opgaven gemaakt zijn, zelfstudie als
// allebei klaar is. Toetsen en deadlines kleuren niet.
//
// Welk nummer bij welke pagina hoort komt uit de zijbalk, dus bij hernummeren
// hoeft hier niets te veranderen. Alles staat in localStorage: alleen in de
// browser van de student zelf, er gaat niets naar een server.
(function () {
  "use strict";

  var KEY = "bms-voortgang";
  var kanOpslaan = true;

  // h: hoofdstukken die gelezen zijn (op bestandsnaam) en taken ("taak:naam"),
  // t: hoofdstukken die herkauwd zijn (tweede keer),
  // o: opgaven die gedaan zijn (op id, "exr-..."),
  // groep: gekozen werkgroep ("" = nog niet gekozen)
  function lees() {
    var s = null;
    try { s = JSON.parse(localStorage.getItem(KEY)); } catch (e) { /* leeg of geblokkeerd */ }
    s = s && typeof s === "object" ? s : {};
    return { h: s.h || {}, t: s.t || {}, o: s.o || {}, groep: s.groep || "" };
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
    if (veld === "t" && staat.t[p]) staat.h[p] = 1;  // herkauwd is ook gelezen
    if (!staat.h[p]) delete staat.t[p];              // niet gelezen, dus ook niet herkauwd
    bewaar();
    ververs();
  }

  // -- knoppen naast de titel en onderaan een hoofdstuk ----------------------
  // Nummer van het hoofdstuk op deze pagina, of null (basiswiskunde, oefenvragen, ...)
  function hoofdstukNummer() {
    var num = document.querySelector("main#quarto-document-content h1.title .chapter-number");
    var t = num ? num.textContent.trim() : "";
    return /^\d+$/.test(t) ? t : null;
  }
  function hoofdstukKnoppen() {
    var main = document.querySelector("main#quarto-document-content");
    var nummer = hoofdstukNummer();
    if (!nummer) return null;
    var titel = main.querySelector("h1.title");
    var hier = pad(location.href);
    var naam = "H" + nummer;

    var vak = el("div", "voortgang-hoofdstuk");
    var knoppen = [el("button", "voortgang-knop voortgang-knop-titel"), el("button", "voortgang-knop")];
    var link = el("a", "", "Naar de studieplanner");
    var planning = document.querySelector('#quarto-sidebar a[href$="planning.html"]');
    vak.appendChild(knoppen[1]);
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
      var af = klaar(hier);
      knoppen.forEach(function (knop) {
        knop.textContent = af ? "✓ " + naam + " gelezen" : naam + " gelezen?";
        knop.setAttribute("aria-pressed", af);
      });
    }
    knoppen.forEach(function (knop) {
      knop.type = "button";
      knop.addEventListener("click", function () { wissel(hier, "h"); });
    });
    return teken;
  }

  // -- opgaven ----------------------------------------------------------------
  // Elke opgave ({#exr-...}) krijgt een rondje om af te vinken. Onderaan de
  // pagina staat welke nog open zijn, en naast de titel hoeveel er af zijn. Zo
  // mis je de opgaven niet die tussen de tekst staan. Een opgave met de klasse
  // .voorbeeld telt niet mee.
  function opgaven() {
    var main = document.querySelector("main#quarto-document-content");
    if (!main || !hoofdstukNummer()) return null;
    var lijst = [];
    main.querySelectorAll(".theorem.exercise[id^='exr-']:not(.voorbeeld)").forEach(function (div) {
      var titel = div.querySelector(".theorem-title");
      var naam = titel ? titel.textContent.replace(/\s+/g, " ").trim() : "Opgave";
      var nr = naam.match(/[\dA-Z]+(?:\.\d+)*(?= |$)/g);
      var knop = el("button", "voortgang-vink voortgang-opgave");
      knop.type = "button";
      knop.addEventListener("click", function () { wissel(div.id, "o"); });
      div.appendChild(knop);  // rechtsonder, dus na het maken van de opgave
      lijst.push({ id: div.id, naam: naam, nr: nr ? nr.filter(function (x) { return /\d/.test(x); })[0] || naam : naam, knop: knop });
    });
    if (!lijst.length) return null;

    var stand = el("div", "voortgang-opgaven");
    stand.setAttribute("aria-live", "polite");
    var vak = main.querySelector(":scope > .voortgang-hoofdstuk");
    main.insertBefore(stand, vak || main.querySelector(":scope > .footnotes-end-of-document, :scope > #quarto-appendix"));
    var rechts = main.querySelector(".voortgang-rechts");
    var kort = el("a", "voortgang-kort");
    if (rechts) rechts.insertBefore(kort, rechts.firstChild);

    return function () {
      var open = lijst.filter(function (o) { return !staat.o[o.id]; });
      lijst.forEach(function (o) {
        var af = !!staat.o[o.id];
        o.knop.textContent = af ? "✓" : "";
        o.knop.classList.toggle("af", af);
        o.knop.setAttribute("aria-pressed", af);
        o.knop.setAttribute("aria-label", o.naam + ": gemaakt");
        o.knop.title = af ? "Gemaakt" : "Nog niet gemaakt (klik om af te vinken)";
      });
      var n = lijst.length - open.length;
      stand.textContent = "";
      stand.classList.toggle("af", !open.length);
      if (!open.length) {
        stand.textContent = lijst.length === 1 ? "✓ De opgave is gemaakt" : "✓ Alle " + lijst.length + " opgaven gemaakt";
      } else {
        stand.appendChild(el("strong", "", n + " van " + lijst.length + (lijst.length === 1 ? " opgave" : " opgaven") + " gemaakt."));
        stand.appendChild(document.createTextNode(" Nog te doen: "));
        open.forEach(function (o, i) {
          var a = el("a", "", o.nr);
          a.href = "#" + o.id;
          a.title = o.naam;
          if (i) stand.appendChild(document.createTextNode(", "));
          stand.appendChild(a);
        });
      }
      kort.textContent = (open.length ? "" : "✓ ") + n + "/" + lijst.length + (lijst.length === 1 ? " opgave" : " opgaven");
      kort.href = "#" + (open.length ? open[0].id : lijst[0].id);
      kort.title = open.length ? "Naar de eerste opgave die nog open is" : "Alle opgaven gemaakt";
      kort.classList.toggle("af", !open.length);
    };
  }

  // -- studieplanner ---------------------------------------------------------
  function planningTabel() {
    var tabel = document.getElementById("planning-tabel");
    if (!tabel) return null;
    var hfst = hoofdstukken(), wiskUrl = wiskundeUrl();

    // { "Modellen/zwermen.html": ["exr-...", ...] }
    var opgavenVan = {};
    try { opgavenVan = JSON.parse(document.getElementById("planning-opgaven").textContent); } catch (e) { /* geen lijst */ }
    // ["Modellen/zwermen.html", ...]: hoofdstukken met een quiz onder "Herkauwen"
    var metQuiz = [];
    try { metQuiz = JSON.parse(document.getElementById("planning-quiz").textContent); } catch (e) { /* geen lijst */ }
    function openOpgaven(p) { return (opgavenVan[p] || []).filter(function (id) { return !staat.o[id]; }); }
    function heeftOpgaven(p) { return (opgavenVan[p] || []).length > 0; }
    function gemaakt(p) { return !openOpgaven(p).length; }  // ook waar als er geen opgaven zijn
    function gelukt(p, veld) { return veld === "o" ? gemaakt(p) : !!staat[veld][p]; }

    // De drie vinkjes, met hun icoontje en uitleg
    var KOLOMMEN = {
      h: { icoon: "📖", uitleg: "Gelezen: vink je zelf af" },
      o: { icoon: "✏️", uitleg: "Gemaakt: komt vanzelf als je alle opgaven in het hoofdstuk hebt afgevinkt" },
      t: { icoon: "🐮", uitleg: "Herkauwd: opnieuw bekeken voor de toets" }
    };
    // Zet een uitleg bij iets; verschijnt direct bij aanwijzen of aantikken (css)
    function metUitleg(node, uitleg) {
      node.classList.add("voortgang-kop");
      node.dataset.uitleg = uitleg;
      node.tabIndex = 0;
      node.setAttribute("aria-label", uitleg);
      return node;
    }
    Object.keys(KOLOMMEN).forEach(function (veld) {
      var th = el("th", "voortgang-kolom");
      th.appendChild(metUitleg(el("span", "voortgang-icoontje", KOLOMMEN[veld].icoon), KOLOMMEN[veld].uitleg));
      tabel.querySelector("thead tr").appendChild(th);
    });

    // Maakt links van de hoofdstuknummers, en geeft terug wat er in de cel staat
    // (bij een werkcollege direct naar het kopje "Opgaven" van dat hoofdstuk)
    function lijst(cel, werkcollege) {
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
          var h = hfst[m[3]];
          link(m[0], h && werkcollege ? { url: h.url + "#opgaven", titel: h.titel + ": opgaven" } : h);
          if (hfst[m[3]]) uit.push({ soort: "hoofdstuk", naam: m[0], titel: m[0] + " " + hfst[m[3]].titel, paden: [hfst[m[3]].pad], url: hfst[m[3]].url });
        } else {
          link(m[0], wiskUrl && { url: wiskUrl });
          uit.push({ soort: "wiskunde", naam: m[0], titel: m[0], paden: [] });
        }
      }
      cel.appendChild(document.createTextNode(tekst.slice(vorige)));
      return uit;
    }

    // Een vakje in de kolom "h" (gelezen), "o" (gemaakt) of "t" (herkauwd)
    function vakje(item, veld) {
      var regel = el("span", "voortgang-regel");
      if (veld === "h" && item.soort === "hoofdstuk") regel.appendChild(el("span", "voortgang-naam", item.naam));
      var los = veld !== "o" && (item.soort === "hoofdstuk" || (item.soort === "taak" && veld === "h"));
      var url = item.url;
      // Is er een quiz, dan staat er een link naartoe naast het rondje
      if (veld === "t" && item.soort === "hoofdstuk" && metQuiz.indexOf(item.paden[0]) >= 0) {
        var quiz = el("a", "voortgang-stand", "quiz");
        quiz.href = url + "#herkauwen";
        quiz.title = "Naar de herkauw-quiz van dit hoofdstuk";
        regel.appendChild(quiz);
      }
      var v = { regel: regel, item: item, veld: veld, los: los, node: el(los ? "button" : veld === "o" && url ? "a" : "span", los ? "voortgang-vink" : "voortgang-stand") };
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
    function activiteit(tr) { return tr.cells[3].textContent.trim(); }
    function isHC(tr) { return activiteit(tr) === "Hoorcollege"; }
    var inHC = {};
    tabel.querySelectorAll("tr[data-id]").forEach(function (tr) {
      if (isHC(tr)) (tr.querySelector(".planning-inhoud").textContent.match(/H\d+/g) || []).forEach(function (h) { inHC[h] = true; });
    });
    tabel.querySelectorAll("tbody").forEach(function (tb) {
      var kop = tb.querySelector(".planning-week th");
      kop.colSpan += 3;
      var week = { tb: tb, teller: el("span", "voortgang-teller"), rijen: [], stof: [] };
      kop.appendChild(week.teller);
      tb.querySelectorAll("tr[data-id]").forEach(function (tr) {
        var groep = tr.dataset.groep, belangrijk = tr.classList.contains("planning-belangrijk");
        var items = lijst(tr.querySelector(".planning-inhoud"), activiteit(tr) === "Werkcollege");
        var cellen = { h: el("td", "voortgang-kolom"), o: el("td", "voortgang-kolom"), t: el("td", "voortgang-kolom") };
        cellen.h.dataset.kop = KOLOMMEN.h.icoon;
        cellen.o.dataset.kop = KOLOMMEN.o.icoon;
        cellen.t.dataset.kop = KOLOMMEN.t.icoon;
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
          ["h", "o", "t"].forEach(function (veld) {
            if (veld !== "h" && (item.soort === "taak" || item.soort === "wiskunde")) return;
            var v = vakje(item, veld);
            cellen[veld].appendChild(v.regel);
            vakjes.push(v);
          });
        });
        tr.appendChild(cellen.h);
        tr.appendChild(cellen.o);
        tr.appendChild(cellen.t);
        week.rijen.push({
          tr: tr, groep: groep, belangrijk: belangrijk, items: items, soort: activiteit(tr)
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
      staat = { h: {}, t: {}, o: {}, groep: lees().groep };
      bewaar();
      teken();
    });

    function teken() {
      var groep = groepen.indexOf(staat.groep) === -1 ? groepen[0] : staat.groep;  // standaard de eerste groep
      select.value = groep;
      vakjes.forEach(function (v) {
        var p = v.item.paden[0];
        if (v.los) {
          var af = !!staat[v.veld][p];
          v.node.textContent = af ? "✓" : "";
          v.node.classList.toggle("af", af);
          v.node.setAttribute("aria-pressed", af);
          v.node.setAttribute("aria-label", v.item.titel + (v.veld === "t" ? ": herkauwd" : v.item.soort === "taak" ? ": gedaan" : ": gelezen"));
          v.node.title = v.item.soort === "taak" ? (af ? "Gedaan" : "Nog niet gedaan")
            : v.veld === "h" ? (af ? "Gelezen" : "Nog niet gelezen")
            : (af ? "Herkauwd" : "Vink dit pas aan als je het hoofdstuk opnieuw hebt bekeken voor de toets");
        } else if (v.item.soort === "hoofdstuk") {
          var alle = (opgavenVan[p] || []).length, open = openOpgaven(p), klaarO = alle > 0 && !open.length;
          v.node.className = klaarO ? "voortgang-vink af" : "voortgang-stand";
          v.node.textContent = !alle ? "–" : klaarO ? "✓" : (alle - open.length) + "/" + alle;
          v.node.title = !alle ? "Dit hoofdstuk heeft geen opgaven"
            : klaarO ? "Alle opgaven gemaakt"
            : (alle - open.length) + " van " + alle + " opgaven gemaakt. Klik om verder te gaan; het vinkje komt vanzelf.";
          if (alle) v.node.href = v.item.url + (open.length ? "#" + open[0] : "");
        } else if (v.item.soort === "reeks") {
          var tel = v.veld === "o" ? v.item.paden.filter(heeftOpgaven) : v.item.paden;
          var n = tel.filter(function (q) { return gelukt(q, v.veld); }).length;
          v.node.textContent = n + "/" + tel.length;
          v.node.classList.toggle("af", n === tel.length);
        }
      });
      function stand(paden, veld) {
        var tel = veld === "o" ? paden.filter(heeftOpgaven) : paden;
        return tel.filter(function (p) { return gelukt(p, veld); }).length + "/" + tel.length;
      }
      // 📖 2/5  ✏️ 1/4  🐮 0/5
      function tellers(node, paden) {
        var woord = { h: "hoofdstukken gelezen", o: "hoofdstukken met alle opgaven gemaakt", t: "hoofdstukken herkauwd" };
        Object.keys(KOLOMMEN).forEach(function (veld, i) {
          var deel = node.children[i] || node.appendChild(el("span", "voortgang-deel"));
          var n = stand(paden, veld);
          deel.textContent = KOLOMMEN[veld].icoon + " " + n;
          metUitleg(deel, n.replace("/", " van ") + " " + woord[veld]);
        });
      }
      weken.forEach(function (w) {
        w.rijen.forEach(function (r) {
          r.tr.hidden = !!(groep && r.groep && r.groep !== groep);
          r.tr.classList.toggle("af", !r.belangrijk && r.items.length > 0 && r.items.every(function (i) {
            return i.paden.every(function (p) {
              if (i.soort === "taak") return klaar(p);
              // Zonder opgaven valt er niets te maken: dan telt gelezen
              if (r.soort === "Hoorcollege" || !heeftOpgaven(p)) return klaar(p);
              return gemaakt(p) && (r.soort === "Werkcollege" || klaar(p));
            });
          }));
        });
        var helemaal = w.stof.length > 0 && w.stof.every(function (p) { return klaar(p) && gemaakt(p); });
        if (w.stof.length) tellers(w.teller, w.stof);
        w.tb.classList.toggle("af", helemaal);
      });
      if (kanOpslaan) tellers(totaal, alles);
      else totaal.textContent = "Je browser slaat je voortgang niet op (privévenster?)";
    }
    return teken;
  }

  // -- vinkje op het eindscherm van de quiz onder "Herkauwen" -----------------
  // De quizzen staan elk in een eigen shadow DOM; hun eindscherm (.endcard in
  // #qz-box) wordt steeds opnieuw opgebouwd, dus we zetten de knop er telkens in.
  function herkauwQuiz() {
    var main = document.querySelector("main#quarto-document-content");
    if (!main || !hoofdstukNummer()) return null;
    var hier = pad(location.href), knop = null;
    var dozen = Array.prototype.map.call(main.querySelectorAll("*"), function (n) {
      return n.shadowRoot && n.shadowRoot.querySelector("#qz-box");
    }).filter(Boolean);
    if (!dozen.length) return null;

    function teken() {
      if (!knop) return;
      var af = !!staat.t[hier];
      knop.textContent = af ? "✓ Herkauwd 🐮" : "Genoeg herkauwd? Vink het af! 🐮";
      knop.classList.toggle("primary", af);
      knop.setAttribute("aria-pressed", af);
    }
    function plaats(doos) {
      var eind = doos.querySelector(".endcard");
      if (!eind || eind.querySelector(".herkauwd")) return;
      var vak = el("div", "herkauwd nomath");
      vak.style.marginTop = "1.2em";
      knop = el("button", "b");
      knop.type = "button";
      knop.style.fontSize = "1rem";
      knop.addEventListener("click", function () {
        wissel(hier, "t");
      });
      vak.appendChild(knop);
      var planning = document.querySelector('#quarto-sidebar a[href$="planning.html"]');
      if (planning) {
        var uitleg = el("p", "muted", "Dit vinkje zie je terug in je ");
        uitleg.style.cssText = "font-size:.85rem;margin:.5em 0 0";
        var a = el("a", "", "studieplanner");
        a.href = planning.href;
        a.style.color = "var(--accent)";
        uitleg.appendChild(a);
        uitleg.appendChild(document.createTextNode("."));
        vak.appendChild(uitleg);
      }
      eind.appendChild(vak);
      var opnieuw = eind.querySelector("#qz-again");
      if (opnieuw) opnieuw.classList.remove("primary");
      teken();
    }
    dozen.forEach(function (doos) {
      new MutationObserver(function () { plaats(doos); }).observe(doos, { childList: true });
      plaats(doos);
    });
    return teken;
  }

  var tekenaars = [hoofdstukKnoppen(), opgaven(), herkauwQuiz(), planningTabel()].filter(Boolean);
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
