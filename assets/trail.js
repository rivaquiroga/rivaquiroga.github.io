// Pixel trail: lights grid cells inside every .trail element. The cells line
// up with the .grid-bg background. A small wandering "walker" leaves a trail
// on its own, and the pointer lights cells when it moves over the area.
(function () {
  "use strict";
  var NS = "http://www.w3.org/2000/svg";
  var GAP = 4; // width of the paper lines between cells (see site.css)
  var reduce = window.matchMedia("(prefers-reduced-motion: reduce)").matches;
  var COLORS = ["#f29f00", "#00b2a9", "#004541"];

  function setup(el) {
    var grid = el.closest(".grid-bg") || document.body;
    var svg = document.createElementNS(NS, "svg");
    svg.setAttribute("shape-rendering", "crispEdges");
    el.appendChild(svg);
    var state = { cols: 0, rows: 0, cell: 20, x0: 0, y0: 0, walker: null };

    function layout() {
      var cell = parseFloat(getComputedStyle(grid).getPropertyValue("--cell")) || 20;
      var g = grid.getBoundingClientRect();
      var r = el.getBoundingClientRect();
      // Offset of the first whole cell inside the trail element.
      var ox = r.left - g.left - grid.clientLeft;
      var oy = r.top - g.top - grid.clientTop;
      var fx = Math.ceil((ox - GAP / 2) / cell);
      var fy = Math.ceil((oy - GAP / 2) / cell);
      state.cell = cell;
      state.x0 = fx * cell + GAP / 2 - ox;
      state.y0 = fy * cell + GAP / 2 - oy;
      state.cols = Math.max(0, Math.floor((r.width - state.x0) / cell));
      state.rows = Math.max(0, Math.floor((r.height - state.y0) / cell));
      svg.setAttribute("viewBox", "0 0 " + r.width + " " + r.height);
      while (svg.firstChild) svg.removeChild(svg.firstChild);
      if (reduce) still();
    }

    function rect(c, r, fill, spark) {
      if (c < 0 || r < 0 || c >= state.cols || r >= state.rows) return;
      var s = state.cell - GAP;
      var el2 = document.createElementNS(NS, "rect");
      el2.setAttribute("x", state.x0 + c * state.cell);
      el2.setAttribute("y", state.y0 + r * state.cell);
      el2.setAttribute("width", s);
      el2.setAttribute("height", s);
      if (spark) {
        el2.setAttribute("class", "spark");
        el2.addEventListener("animationend", function () { el2.remove(); });
      } else {
        el2.setAttribute("fill", fill);
      }
      svg.appendChild(el2);
    }

    // With reduced motion: a fixed staircase of pixels instead of animation.
    function still() {
      var c = 0, r = state.rows - 1, i = 0;
      while (c < state.cols && r >= 0) {
        rect(c, r, COLORS[i % 3]);
        if (i % 2) r--; else c++;
        i++;
      }
    }

    function step() {
      if (!state.cols || !state.rows || document.hidden) return;
      var w = state.walker;
      if (!w || w.c < 0 || w.r < 0 || w.c >= state.cols || w.r >= state.rows) {
        w = state.walker = { c: 0, r: Math.floor(Math.random() * state.rows), dc: 1, dr: 0 };
      }
      rect(w.c, w.r, null, true);
      // Mostly forward, sometimes up or down.
      var t = Math.random();
      if (t < 0.18) { w.dc = 0; w.dr = Math.random() < 0.5 ? -1 : 1; }
      else if (t < 0.6) { w.dc = 1; w.dr = 0; }
      if (w.r + w.dr < 0 || w.r + w.dr >= state.rows) w.dr = -w.dr;
      w.c += w.dc; w.r += w.dr;
    }

    function pointer(ev) {
      var r = el.getBoundingClientRect();
      var c = Math.floor((ev.clientX - r.left - state.x0) / state.cell);
      var row = Math.floor((ev.clientY - r.top - state.y0) / state.cell);
      rect(c, row, null, true);
    }

    layout();
    var t;
    window.addEventListener("resize", function () { clearTimeout(t); t = setTimeout(layout, 120); });
    if (!reduce) {
      setInterval(step, 140);
      el.addEventListener("pointermove", pointer);
      el.addEventListener("pointerdown", pointer);
    }
  }

  function init() { document.querySelectorAll(".trail").forEach(setup); }
  if (document.readyState === "loading") document.addEventListener("DOMContentLoaded", init);
  else init();
})();
