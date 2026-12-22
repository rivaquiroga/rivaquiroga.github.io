// The retro desktop. The page already works without this file: the window of
// the current URL is visible, with its title bar, and every icon is a normal
// link. This script makes the title bar work, opens windows in place (each keeps its own URL), the
// project files, copy buttons, random.txt, the Chile clock and the screensaver.
(function () {
  "use strict";
  // The "js" class is set by a line in the <head> (_quarto.yml), before the
  // page is drawn; this is in case that line is missing.
  document.documentElement.classList.add("js");

  var desk = document.querySelector(".desktop");
  if (!desk) return;
  var data = JSON.parse(document.getElementById("desktop-data").textContent);
  var T = data.text;
  var narrow = window.matchMedia("(max-width: 760px)");
  var SITE = " – Riva Quiroga";
  var z = 20;

  var wins = {};
  desk.querySelectorAll(".window").forEach(function (w) { wins[w.dataset.key] = w; });

  // Things that change without moving the focus (a phrase in random.txt,
  // "copied") are read aloud through this hidden live region.
  var live = document.createElement("div");
  live.className = "sr-only";
  live.setAttribute("aria-live", "polite");
  document.body.appendChild(live);
  function announce(text) {
    live.textContent = "";
    setTimeout(function () { live.textContent = text; }, 60);
  }
  function isVisible(el) { return !!el && el.getClientRects().length > 0; }

  // Links in the data are relative to this page; make them absolute now,
  // because pushState changes the page they would be relative to.
  function absAll(o) { Object.keys(o).forEach(function (k) { o[k] = new URL(o[k], location.href).href; }); }
  absAll(data.urls); absAll(data.projects); absAll(data.other.urls); absAll(data.other.projects);
  desk.querySelectorAll("a[href]").forEach(function (a) { a.setAttribute("href", a.href); });
  desk.querySelectorAll(".project-detail[data-url]").forEach(function (d) { d.dataset.url = new URL(d.dataset.url, location.href).href; });

  // URL path -> {key, project}
  function abs(u) { return new URL(u, location.href).pathname; }
  var routes = {};
  Object.keys(data.urls).forEach(function (k) { routes[abs(data.urls[k])] = { key: k }; });
  Object.keys(data.projects).forEach(function (id) { routes[abs(data.projects[id])] = { key: "projects", project: id }; });
  function here() { return routes[location.pathname] || routes[location.pathname + "/"] || null; }

  // ------------------------------------------------------------ chrome --
  // The title bars come in the page (window_bar() in R/desktop.R).
  Object.keys(wins).forEach(function (key) {
    var w = wins[key];
    // Each window is a non-modal dialog named by its title, which is also a
    // heading, so screen readers can jump from window to window.
    w.setAttribute("role", "dialog");
    w.setAttribute("aria-labelledby", "wintitle-" + key);
    var bar = w.querySelector(".window-bar");
    var close = bar.querySelector(".win-close");
    var max = bar.querySelector(".win-max");
    // Without JavaScript the x is a link to the landing page; here it closes
    // the window in place, so it is a button.
    close.setAttribute("role", "button");
    close.addEventListener("click", function (ev) {
      if (ev.metaKey || ev.ctrlKey || ev.shiftKey) return;
      ev.preventDefault();
      closeWin(key);
    });
    close.addEventListener("keydown", function (ev) {
      if (ev.key === " ") { ev.preventDefault(); closeWin(key); }
    });
    // "About" boxes (.is-dialog) have no maximize button.
    if (max) max.addEventListener("click", function () {
      var on = w.classList.toggle("is-max");
      max.setAttribute("aria-label", on ? T.restore : T.maximize);
      max.title = on ? T.restore : T.maximize;
    });
    w.addEventListener("pointerdown", function () { front(key, true); });
    drag(w, bar);
  });

  // Windows can be moved by their title bar on large screens.
  function drag(w, bar) {
    bar.addEventListener("pointerdown", function (ev) {
      if (narrow.matches || w.classList.contains("is-max") || ev.target.closest(".win-btn")) return;
      var r = w.getBoundingClientRect(), d = desk.getBoundingClientRect();
      var dx = ev.clientX - r.left, dy = ev.clientY - r.top;
      w.style.width = r.width + "px";
      w.style.height = r.height + "px";
      w.style.bottom = "auto";
      bar.setPointerCapture(ev.pointerId);
      function move(e) {
        var x = Math.min(Math.max(e.clientX - d.left - dx, -r.width + 80), d.width - 80);
        var y = Math.min(Math.max(e.clientY - d.top - dy, 52), d.height - 40);
        w.style.left = x + "px";
        w.style.top = y + "px";
      }
      function up() { bar.removeEventListener("pointermove", move); bar.removeEventListener("pointerup", up); }
      bar.addEventListener("pointermove", move);
      bar.addEventListener("pointerup", up);
    });
  }

  // ----------------------------------------------------------- windows --
  function topKey() {
    var best = null, bz = -1;
    Object.keys(wins).forEach(function (k) {
      var w = wins[k];
      if (w.classList.contains("is-open") && +(w.style.zIndex || 0) > bz) { best = k; bz = +(w.style.zIndex || 0); }
    });
    return best;
  }

  function urlOf(key) {
    var w = wins[key];
    var d = key === "projects" && w.querySelector(".project-detail.is-open");
    return d ? d.dataset.url : data.urls[key];
  }
  function titleOf(key) {
    var w = wins[key];
    var d = key === "projects" && w.querySelector(".project-detail.is-open");
    return d ? w.dataset.title + "/" + d.dataset.file : w.dataset.title;
  }

  function sync(push) {
    var key = topKey();
    document.querySelectorAll(".icon.is-active").forEach(function (i) { i.classList.remove("is-active"); });
    if (!key) return;
    var icon = desk.querySelector('.icon[data-win="' + key + '"]');
    if (icon) icon.classList.add("is-active");
    wins[key].querySelector(".window-title").textContent = titleOf(key);
    document.title = titleOf(key) + SITE;
    var url = urlOf(key);
    if (abs(url) !== location.pathname) {
      try { history[push ? "pushState" : "replaceState"]({ key: key }, "", url); } catch (e) { /* sandboxed frames */ }
    }
    // The language link points to the same window in the other language.
    var other = document.querySelector(".menubar .lang-switch");
    var d = key === "projects" && wins.projects.querySelector(".project-detail.is-open");
    if (other) other.setAttribute("href", d ? data.other.projects[d.dataset.project] : data.other.urls[key]);
  }

  function front(key, replace) {
    var w = wins[key];
    if (!w.classList.contains("is-open")) return;
    if (+(w.style.zIndex || 0) !== z) w.style.zIndex = ++z;
    if (replace) sync(false);
  }

  function openWin(key, push) {
    var w = wins[key];
    if (!w) return;
    if (narrow.matches) {
      // One window at a time on phones.
      Object.keys(wins).forEach(function (k) { if (k !== key) wins[k].classList.remove("is-open", "is-max"); });
    }
    w.classList.add("is-open");
    w.style.zIndex = ++z;
    sync(push);
    var body = w.querySelector(".window-body");
    if (body) body.focus({ preventScroll: true });
  }

  // When a window closes, the focus goes back to whatever opened it (the
  // icon, or the menu it was chosen from), or else to the window in front.
  var opener = {};
  function focusAfterClose(key) {
    var o = opener[key];
    if (o && !isVisible(o)) { var wrap = o.closest(".menu-wrap"); o = wrap && wrap.querySelector(".menu-item"); }
    if (!isVisible(o)) { var k = topKey(); o = k && wins[k].querySelector(".window-body"); }
    if (!isVisible(o)) o = desk.querySelector('.icon[data-win="' + key + '"]');
    if (isVisible(o)) o.focus();
  }

  function closeWin(key) {
    var hadFocus = wins[key].contains(document.activeElement);
    wins[key].classList.remove("is-open", "is-max");
    if (key === "projects") showProject(null);
    sync(false);
    if (hadFocus) focusAfterClose(key);
  }

  // Desktop icons, menu entries and win: links in texts open their window
  // in place. From the menu bar, the window opens at its top.
  function scrollTop(key) {
    var body = wins[key].querySelector(".window-body");
    if (body) body.scrollTop = 0;
  }
  desk.querySelectorAll("a[data-win]").forEach(function (a) {
    a.addEventListener("click", function (ev) {
      if (ev.metaKey || ev.ctrlKey || ev.shiftKey || !wins[a.dataset.win]) return;
      ev.preventDefault();
      opener[a.dataset.win] = a;
      closeMenus();
      openWin(a.dataset.win, true);
      if (a.closest(".menubar")) scrollTop(a.dataset.win);
    });
  });
  desk.querySelectorAll(".window-body").forEach(function (b) { b.tabIndex = -1; });

  // ---------------------------------------------------------- projects --
  var pw = wins.projects;
  function showProject(id) {
    if (!pw) return;
    pw.querySelectorAll(".project-detail").forEach(function (d) { d.classList.toggle("is-open", d.dataset.project === id); });
    pw.classList.toggle("show-detail", !!id);
    var body = pw.querySelector(".window-body");
    if (body) body.scrollTop = 0;
  }
  if (pw) {
    pw.querySelectorAll(".file[data-project]").forEach(function (a) {
      a.addEventListener("click", function (ev) {
        if (ev.metaKey || ev.ctrlKey || ev.shiftKey) return;
        ev.preventDefault();
        showProject(a.dataset.project);
        front("projects");
        sync(true);
        // The file grid is hidden now: move the focus to the open detail.
        var d = pw.querySelector(".project-detail.is-open");
        if (d) d.focus();
      });
    });
    pw.querySelectorAll(".project-detail").forEach(function (d) { d.tabIndex = -1; });
    pw.querySelector(".project-back").addEventListener("click", function () {
      var d = pw.querySelector(".project-detail.is-open");
      showProject(null);
      sync(true);
      // Back in the folder: the focus goes to the file that was open.
      var f = d && pw.querySelector('.file[data-project="' + d.dataset.project + '"]');
      if (f) f.focus();
    });
  }

  // Back and forward buttons.
  window.addEventListener("popstate", function () {
    var h = here();
    if (!h) return;
    if (h.key === "projects") showProject(h.project || null);
    openWin(h.key, false);
  });

  // Start: the window of the URL. On large screens now.txt stays open
  // underneath, so the desktop never opens empty of context.
  var start = here() || { key: desk.dataset.open.split("/")[0] };
  if (!narrow.matches && start.key !== "now" && wins.now) {
    wins.now.classList.add("is-open");
    wins.now.style.zIndex = ++z;
  }
  if (start.key === "projects") showProject(start.project || null);
  openWin(start.key, false);

  // ------------------------------------------------- bio and random.txt --
  desk.querySelectorAll(".copy-btn").forEach(function (b) {
    var label = b.textContent;
    b.addEventListener("click", function () {
      var text = document.getElementById(b.dataset.copy).textContent;
      var done = function () {
        b.textContent = b.dataset.done;
        announce(b.dataset.done);
        setTimeout(function () { b.textContent = label; }, 1600);
      };
      if (navigator.clipboard) navigator.clipboard.writeText(text).then(done, function () {});
    });
  });

  var phrases = desk.querySelectorAll(".random-list li");
  var shown = -1;
  function another() {
    if (!phrases.length) return;
    var i;
    do { i = Math.floor(Math.random() * phrases.length); } while (phrases.length > 1 && i === shown);
    if (shown >= 0) phrases[shown].classList.remove("is-shown");
    phrases[i].classList.add("is-shown");
    shown = i;
  }
  another();
  var next = desk.querySelector(".random-next");
  if (next) next.addEventListener("click", function () { if (!phrases.length) return; another(); announce(phrases[shown].textContent); });

  // ---------------------------------------------------------- the clock --
  var fmt = new Intl.DateTimeFormat("es-CL", { hour: "2-digit", minute: "2-digit", hour12: false, timeZone: "America/Santiago" });
  function tick() {
    var t = fmt.format(new Date());
    document.querySelectorAll(".clock, .ss-clock").forEach(function (c) { c.textContent = t; });
    // Read aloud as "14:32, time in Chile: screensaver": the time, and what the button does.
    var btn = desk.querySelector(".clock-btn");
    if (btn) btn.setAttribute("aria-label", t + ", " + T.chile + ": " + T.screensaver);
  }
  tick();
  setInterval(tick, 5000);

  // ---------------------------------------------------------- the menus --
  // file, view and help (one ☰ menu on phones). Once a menu is open,
  // moving the pointer over another one opens that one, as in a real menu bar.
  var menus = Array.prototype.slice.call(desk.querySelectorAll(".menubar .menu-wrap"));
  function closeMenus(except) {
    menus.forEach(function (m) {
      if (m === except) return;
      m.classList.remove("is-open");
      m.querySelector(".menu-item").setAttribute("aria-expanded", "false");
      m.querySelectorAll(".menu-sub.is-open").forEach(function (s) {
        s.classList.remove("is-open");
        s.querySelector(".has-sub").setAttribute("aria-expanded", "false");
      });
    });
  }
  function openMenu(m) {
    closeMenus(m);
    m.classList.add("is-open");
    m.querySelector(".menu-item").setAttribute("aria-expanded", "true");
  }
  menus.forEach(function (m) {
    var b = m.querySelector(".menu-item");
    b.addEventListener("click", function (ev) {
      ev.stopPropagation();
      if (m.classList.contains("is-open")) closeMenus(); else openMenu(m);
    });
    b.addEventListener("pointerenter", function () {
      if (!m.classList.contains("is-open") && menus.some(function (x) { return x.classList.contains("is-open"); })) openMenu(m);
    });
  });
  desk.querySelectorAll(".menu-sub > .menu-entry").forEach(function (b) {
    b.addEventListener("click", function (ev) {
      ev.stopPropagation();
      var on = b.parentNode.classList.toggle("is-open");
      b.setAttribute("aria-expanded", on ? "true" : "false");
    });
  });
  document.addEventListener("click", function () { closeMenus(); });

  var actions = {
    "close-all": function () { Object.keys(wins).forEach(function (k) { if (wins[k].classList.contains("is-open")) closeWin(k); }); },
    "screensaver": function () { startSaver(); }
  };
  desk.querySelectorAll("[data-action]").forEach(function (b) {
    b.addEventListener("click", function (ev) {
      ev.stopPropagation();
      closeMenus();
      actions[b.dataset.action]();
      // The entry is hidden now that its menu is closed: keep the focus on the menu button.
      var wrap = b.closest(".menu-wrap");
      if (wrap && !isVisible(document.activeElement)) wrap.querySelector(".menu-item").focus();
    });
  });

  // ---------------------------------------------------------- upcoming --
  // Upcoming entries are chosen when the site is built. Check again with
  // today's date, in case the site is older.
  var today = new Intl.DateTimeFormat("en-CA", { timeZone: "America/Santiago" }).format(new Date());
  function future(d) { return d >= today.slice(0, d.length); }
  desk.querySelectorAll(".win-upcoming li[data-until]").forEach(function (li) {
    if (!future(li.dataset.until)) li.hidden = true;   // already happened
  });
  if (wins.upcoming) {
    var empty = wins.upcoming.querySelector(".empty");
    if (empty) empty.hidden = !!wins.upcoming.querySelector("li.item:not([hidden])");
  }

  // -------------------------------------------------------- screensaver --
  var saver = null, idle;
  var IDLE_MS = 120000;
  var reduce = window.matchMedia("(prefers-reduced-motion: reduce)").matches;

  function startSaver() {
    if (saver) return;
    closeMenus();
    saver = document.createElement("div");
    saver.className = "screensaver grid-bg";
    // Only something to look at: screen readers keep reading the page below.
    saver.setAttribute("aria-hidden", "true");
    var NS = "http://www.w3.org/2000/svg";
    var svg = document.createElementNS(NS, "svg");
    svg.setAttribute("shape-rendering", "crispEdges");
    var cell = parseFloat(getComputedStyle(desk).getPropertyValue("--cell")) || 20;
    var cols = Math.ceil(innerWidth / cell), rows = Math.ceil(innerHeight / cell);
    // A pixel snake that wanders across the screen. Each cell lights up a
    // little after the previous one; the animation loops.
    var c = 0, r = Math.floor(rows / 3), n = Math.min(cols * 3, 360), period = 7;
    for (var i = 0; i < n; i++) {
      var rect = document.createElementNS(NS, "rect");
      rect.setAttribute("x", c * cell + 2);
      rect.setAttribute("y", r * cell + 2);
      rect.setAttribute("width", cell - 4);
      rect.setAttribute("height", cell - 4);
      rect.style.animationDelay = (-period + (i / n) * period).toFixed(3) + "s";
      if (reduce) rect.style.fill = i % 3 ? "#00b2a9" : "#f29f00";
      svg.appendChild(rect);
      var t = Math.random();
      if (t < 0.2) r = Math.max(1, r - 1); else if (t < 0.4) r = Math.min(rows - 2, r + 1); else c++;
      if (c >= cols) { c = 0; r = Math.floor(Math.random() * rows); }
    }
    saver.appendChild(svg);
    var center = document.createElement("div");
    center.className = "ss-center";
    center.innerHTML = '<span class="ss-clock"></span><span class="ss-label"></span>';
    center.querySelector(".ss-label").textContent = T.chile;
    var hint = document.createElement("span");
    hint.className = "ss-hint";
    hint.textContent = T.hint;
    saver.append(center, hint);
    document.body.appendChild(saver);
    tick();
    saver.dataset.since = Date.now();
  }

  function stopSaver() {
    if (saver && Date.now() - saver.dataset.since > 600) { saver.remove(); saver = null; }
    clearTimeout(idle);
    idle = setTimeout(startSaver, IDLE_MS);
  }
  // Any sign of someone there stops it, or keeps it from starting. A screen
  // reader in reading mode keeps the arrow keys to itself, but it moves the
  // focus or scrolls the text it reads into view: focusin and scroll.
  ["pointermove", "pointerdown", "keydown", "wheel", "touchstart", "focusin"].forEach(function (e) {
    window.addEventListener(e, stopSaver, { passive: true });
  });
  window.addEventListener("scroll", stopSaver, { passive: true, capture: true });
  stopSaver();

  // The clock starts the screensaver (the pin next to it opens "upcoming").
  var clockBtn = desk.querySelector(".clock-btn");
  if (clockBtn) clockBtn.addEventListener("click", function (ev) {
    ev.stopPropagation();
    closeMenus();
    startSaver();
  });

  // Escape closes an open menu, or else the window in front.
  document.addEventListener("keydown", function (ev) {
    if (ev.key !== "Escape" || saver) return;
    if (menus.some(function (m) { return m.classList.contains("is-open"); })) { closeMenus(); return; }
    var k = topKey();
    if (k) closeWin(k);
  });
})();
