/* =============================================================================
 * player.js -- draws frames from core.js and provides the controls
 *
 * Animatedplyr2.mount(el, payload) builds the whole player inside `el`.
 * Position is (step, frame): a step is one transformation in the pipeline,
 * a frame is one moment inside that step's animation.
 * ========================================================================== */
(function (root) {
  "use strict";

  var Core = root.AnimatedplyrCore;
  var BASE_MS = 1500;
  var SPEEDS = [0.5, 1, 1.5, 2, 3];

  function h(tag, cls, text) {
    var el = document.createElement(tag);
    if (cls) el.className = cls;
    if (text !== undefined && text !== null) el.textContent = text;
    return el;
  }

  function dimsText(d) {
    if (!d) return "?";
    return Number(d[0]).toLocaleString("en-US") + " × " + d[1];
  }

  function mount(el, x) {
    var steps = Core.arr(x.steps);
    var inspect = Core.arr(x.inspect);
    var opts = x.options || {};
    var frames = steps.map(Core.buildFrames);
    var pipe = x.pipe || "|>";
    var state = { step: 0, frame: 0, playing: false, speed: opts.speed || 1,
                  view: "anim", side: "out" };
    var timer = null;

    el.innerHTML = "";
    var rootEl = h("div", "ap2");
    rootEl.tabIndex = 0;
    el.appendChild(rootEl);

    /* ---- toolbar ---- */
    var bar = h("div", "ap2-bar");
    function button(text, title, fn) {
      var b = h("button", "ap2-btn", text);
      b.type = "button";
      b.title = title;
      b.setAttribute("aria-label", title);
      b.addEventListener("click", fn);
      bar.appendChild(b);
      return b;
    }
    var btnRestart = button("↺ Restart", "Restart from the first step", function () { stop(); go(0, 0); });
    var btnPrevStep = button("◀ Step", "Previous transformation", function () { stop(); prevStep(); });
    var btnPrev = button("‹", "Previous frame", function () { stop(); back(); });
    var btnPlay = button("▶ Play", "Play or pause", function () { state.playing ? stop() : play(); });
    btnPlay.className += " ap2-play";
    var btnNext = button("›", "Next frame", function () { stop(); advance(); });
    var btnNextStep = button("Step ▶", "Next transformation", function () { stop(); nextStep(); });

    var speedWrap = h("label", "ap2-speed", "Speed ");
    var speedSel = h("select");
    var speedList = SPEEDS.slice();
    if (speedList.indexOf(state.speed) < 0) { speedList.push(state.speed); speedList.sort(function (a, b) { return a - b; }); }
    speedList.forEach(function (s) {
      var o = h("option", null, s + "×");
      o.value = s;
      if (s === state.speed) o.selected = true;
      speedSel.appendChild(o);
    });
    speedSel.addEventListener("change", function () {
      state.speed = parseFloat(speedSel.value);
      applySpeed();
      if (state.playing) { stop(); play(); }
    });
    speedWrap.appendChild(speedSel);
    bar.appendChild(speedWrap);

    var tabs = h("div", "ap2-tabs");
    var tabAnim = h("button", "ap2-tab", "Animation");
    var tabData = h("button", "ap2-tab", "Data");
    tabAnim.type = tabData.type = "button";
    tabAnim.addEventListener("click", function () { state.view = "anim"; draw(); });
    tabData.addEventListener("click", function () { stop(); state.view = "data"; draw(); });
    tabs.appendChild(tabAnim);
    tabs.appendChild(tabData);
    bar.appendChild(tabs);
    rootEl.appendChild(bar);

    /* ---- code panel: one line per step ---- */
    var code = h("div", "ap2-code");
    var lineEls = steps.map(function (s, i) {
      var line = h("div", "ap2-line");
      line.appendChild(h("span", "ap2-ln", i === 0 ? "data" : String(i)));
      var text = (i === 0 ? "" : "  ") + s.code + (i < steps.length - 1 ? " " + pipe : "");
      line.appendChild(h("code", null, text));
      if (s.kind === "error") line.className += " ap2-line-error";
      if (s.kind === "skipped") line.className += " ap2-line-skipped";
      line.title = i === 0 ? "Starting data" : "Go to step " + i;
      line.addEventListener("click", function () { stop(); go(i, 0); });
      code.appendChild(line);
      return line;
    });
    rootEl.appendChild(code);

    /* ---- status line ---- */
    var status = h("div", "ap2-status");
    rootEl.appendChild(status);

    /* ---- animation stage ---- */
    var stage = h("div", "ap2-stage");
    var labelEl = h("div", "ap2-label");
    var tableWrap = h("div", "ap2-tablewrap");
    var tableEl = h("div", "ap2-table");
    var pillEl = h("div", "ap2-pill");
    var notesEl = h("div", "ap2-notes");
    var tablesEl = h("div", "ap2-tables");
    var mainEl = h("div", "ap2-main");
    var mainTitle = h("div", "ap2-otitle");
    var othersEl = h("div", "ap2-others");
    tableWrap.appendChild(tableEl);
    mainEl.appendChild(mainTitle);
    mainEl.appendChild(tableWrap);
    tablesEl.appendChild(mainEl);
    tablesEl.appendChild(othersEl);
    stage.appendChild(labelEl);
    stage.appendChild(tablesEl);
    stage.appendChild(pillEl);
    stage.appendChild(notesEl);
    rootEl.appendChild(stage);

    /* ---- data view ---- */
    var dataEl = h("div", "ap2-data");
    rootEl.appendChild(dataEl);

    /* ---- frame dots ---- */
    var dotsEl = h("div", "ap2-dots");
    rootEl.appendChild(dotsEl);

    function applySpeed() {
      rootEl.style.setProperty("--ap2-ms", Math.round(600 / state.speed) + "ms");
    }

    /* ---- keyed table renderer ---- */
    var rowEls = {};   /* key -> element */

    function drawCells(rowEl, colDefs, cells, isHeader) {
      var old = {};
      Array.prototype.forEach.call(rowEl.querySelectorAll(":scope > .ap2-cell"), function (c) {
        old[c.getAttribute("data-col")] = c;
      });
      colDefs.forEach(function (col, i) {
        var c = old[col.name];
        if (c) { delete old[col.name]; } else {
          c = h("div");
          c.setAttribute("data-col", col.name);
        }
        var cell = isHeader ? { text: col.name, state: col.state } : cells[i];
        var cls = "ap2-cell" + (isHeader ? " ap2-head" : "") + " ap2-s-" + cell.state;
        if (!isHeader && col.state === "gone") cls += " ap2-s-gone";
        var isNA = (cell.text === null || cell.text === undefined);
        if (isNA) cls += " ap2-na";
        c.className = cls;
        var text = isNA ? "NA" : String(cell.text);
        if (c.getAttribute("data-text") !== text) {
          c.textContent = text;
          c.setAttribute("data-text", text);
          c.title = text;
        }
        if (isHeader && col.was) {
          c.title = "was: " + col.was;
          var was = h("span", "ap2-was", col.was + " →");
          c.insertBefore(was, c.firstChild);
        }
        rowEl.appendChild(c);
      });
      Object.keys(old).forEach(function (k) { rowEl.removeChild(old[k]); });
    }

    function drawFrame(frame, animate) {
      var first = {};
      if (animate) {
        Object.keys(rowEls).forEach(function (k) {
          first[k] = rowEls[k].getBoundingClientRect().top;
        });
      }
      var seen = {};
      var order = [];

      var head = rowEls.__head;
      if (!head) { head = rowEls.__head = h("div", "ap2-row ap2-headrow"); }
      drawCells(head, frame.cols, null, true);
      seen.__head = true;
      order.push(head);

      frame.rows.forEach(function (r) {
        var key = "k:" + r.key;
        var rowEl = rowEls[key];
        var isNew = !rowEl;
        if (isNew) { rowEl = rowEls[key] = h("div"); }
        var cls = "ap2-row ap2-r-" + r.state;
        if (r.g !== null && r.g !== undefined) cls += " ap2-g ap2-g" + ((r.g - 1) % 8);
        if (isNew && animate) cls += " ap2-enter";
        rowEl.className = cls;
        rowEl.setAttribute("data-key", r.key);
        drawCells(rowEl, frame.cols, r.cells, false);
        var tag = rowEl.querySelector(":scope > .ap2-tag");
        var tagText = r.badge || r.reason || "";
        if (tagText) {
          if (!tag) { tag = h("div", "ap2-tag"); }
          tag.textContent = tagText;
          tag.className = "ap2-tag" + (r.reason ? " ap2-tag-why" : "");
          rowEl.appendChild(tag);
        } else if (tag) {
          rowEl.removeChild(tag);
        }
        seen[key] = true;
        order.push(rowEl);
      });

      Object.keys(rowEls).forEach(function (k) {
        if (!seen[k]) {
          if (rowEls[k].parentNode) rowEls[k].parentNode.removeChild(rowEls[k]);
          delete rowEls[k];
        }
      });
      order.forEach(function (elx) { tableEl.appendChild(elx); });

      var empty = tableEl.querySelector(".ap2-empty");
      if (empty) tableEl.removeChild(empty);
      var visibleRows = frame.rows.filter(function (r) { return r.state !== "gone"; }).length;
      if (!frame.cols.length || !visibleRows) {
        tableEl.appendChild(h("div", "ap2-empty",
          !frame.cols.length ? "(no columns)" : "(0 rows)"));
      }

      /* FLIP: rows that changed position slide from where they were. */
      if (animate && typeof head.animate === "function") {
        var ms = 600 / state.speed;
        Object.keys(rowEls).forEach(function (k) {
          if (first[k] === undefined) return;
          var dy = first[k] - rowEls[k].getBoundingClientRect().top;
          if (Math.abs(dy) > 1 && !/ap2-r-gone/.test(rowEls[k].className)) {
            rowEls[k].animate(
              [{ transform: "translateY(" + dy + "px)" }, { transform: "none" }],
              { duration: ms, easing: "ease-in-out" });
          }
        });
      }
    }

    function resetTable() {
      tableEl.innerHTML = "";
      rowEls = {};
    }

    /* ---- the other tables of a join or bind_rows, beside the main one ---- */
    function drawOthers(frame) {
      var others = frame.others || [];
      othersEl.innerHTML = "";
      mainTitle.style.display = others.length ? "" : "none";
      mainTitle.textContent = "";
      if (!others.length) return;
      mainTitle.appendChild(h("span", "ap2-oname", "Data in the pipeline"));
      others.forEach(function (o) {
        var box = h("div", "ap2-other");
        var title = h("div", "ap2-otitle");
        title.appendChild(h("code", "ap2-oname", o.code));
        title.appendChild(h("span", "ap2-odims", dimsText(o.dims)));
        title.title = o.code;
        box.appendChild(title);
        var t = h("div", "ap2-table");
        var head = h("div", "ap2-row ap2-headrow");
        drawCells(head, o.cols, null, true);
        t.appendChild(head);
        o.rows.forEach(function (r) {
          var rowEl = h("div", "ap2-row ap2-r-" + r.state);
          rowEl.setAttribute("data-key", r.key);
          drawCells(rowEl, o.cols, r.cells, false);
          t.appendChild(rowEl);
        });
        if (!o.cols.length || !o.rows.length) {
          t.appendChild(h("div", "ap2-empty", !o.cols.length ? "(no columns)" : "(0 rows)"));
        }
        var wrap = h("div", "ap2-tablewrap");
        wrap.appendChild(t);
        box.appendChild(wrap);
        var more = [];
        if (o.hidden_rows > 0) more.push(o.hidden_rows.toLocaleString("en-US") + " more row" + (o.hidden_rows === 1 ? "" : "s"));
        if (o.hidden_cols > 0) more.push(o.hidden_cols + " more column" + (o.hidden_cols === 1 ? "" : "s"));
        if (more.length) box.appendChild(h("div", "ap2-pill", "Not drawn: " + more.join(", ")));
        othersEl.appendChild(box);
      });
    }

    /* ---- data view ---- */
    function drawData() {
      dataEl.innerHTML = "";
      var s = state.step;
      var canIn = s > 0;
      var side = (state.side === "in" && canIn) ? "in" : "out";
      var idx = side === "in" ? s - 1 : s;
      var tab = inspect[idx];

      var bar2 = h("div", "ap2-databar");
      if (canIn) {
        ["in", "out"].forEach(function (which) {
          var b = h("button", "ap2-tab" + (side === which ? " ap2-on" : ""),
                    which === "in" ? "Input of step " + s : "Output of step " + s);
          b.type = "button";
          b.addEventListener("click", function () { state.side = which; drawData(); });
          bar2.appendChild(b);
        });
      } else {
        bar2.appendChild(h("span", null, "Starting data"));
      }
      dataEl.appendChild(bar2);

      if (!tab) {
        dataEl.appendChild(h("div", "ap2-empty", "This step produced no data."));
        return;
      }
      var rows = Core.arr(tab.rows), colsN = Core.arr(tab.cols), types = Core.arr(tab.types);
      var groups = Core.arr(tab.groups);
      var cap = dimsText([tab.n_rows, tab.n_cols]) +
        (groups.length ? " · grouped by " + groups.join(", ") : "") +
        (rows.length < tab.n_rows ? " · first " + rows.length + " rows shown" : "");
      dataEl.appendChild(h("div", "ap2-datacap", cap));

      var scroller = h("div", "ap2-datascroll");
      var t = h("table", "ap2-datatable");
      var thead = h("thead"), tr = h("tr");
      tr.appendChild(h("th", "ap2-rn", ""));
      colsN.forEach(function (c, i) {
        var th = h("th", has(groups, c) ? "ap2-gcol" : null, c);
        th.appendChild(h("span", "ap2-type", types[i] || ""));
        tr.appendChild(th);
      });
      thead.appendChild(tr);
      t.appendChild(thead);
      var tbody = h("tbody");
      rows.forEach(function (r, i) {
        var row = h("tr");
        row.appendChild(h("td", "ap2-rn", String(i + 1)));
        Core.arr(r).forEach(function (v) {
          var na = (v === null || v === undefined);
          row.appendChild(h("td", na ? "ap2-na" : null, na ? "NA" : String(v)));
        });
        if (!colsN.length) row.appendChild(h("td", "ap2-na", ""));
        tbody.appendChild(row);
      });
      t.appendChild(tbody);
      scroller.appendChild(t);
      dataEl.appendChild(scroller);
    }

    function has(list, v) { return list.indexOf(v) >= 0; }

    /* ---- everything that depends on the position ---- */
    var lastStep = -1;

    function draw() {
      var s = steps[state.step];
      var fr = frames[state.step];
      var frame = fr[state.frame];

      lineEls.forEach(function (l, i) {
        l.classList.toggle("ap2-current", i === state.step);
        l.classList.toggle("ap2-done", i < state.step);
      });
      var cur = lineEls[state.step];
      if (cur && code.scrollHeight > code.clientHeight) {
        code.scrollTop = Math.max(0, cur.offsetTop - code.clientHeight / 2);
      }

      status.innerHTML = "";
      status.appendChild(h("span", "ap2-stepno",
        state.step === 0 ? "Start" : "Step " + state.step + " of " + (steps.length - 1)));
      status.appendChild(h("code", "ap2-stepcode", s.code));
      var d = s.dims || {};
      var dimEl = h("span", "ap2-dims");
      if (state.step === 0) {
        dimEl.textContent = dimsText(Core.arr(d.before));
      } else {
        dimEl.appendChild(h("span", "ap2-dim-before", dimsText(Core.arr(d.before))));
        dimEl.appendChild(document.createTextNode(" → "));
        dimEl.appendChild(h("span", "ap2-dim-after",
          d.after ? dimsText(Core.arr(d.after)) : "error"));
      }
      dimEl.title = "rows × columns, before → after this step";
      status.appendChild(dimEl);
      var g = s.groups || {};
      var ga = Core.arr(/^(after|group|collapse)$/.test(frame.phase) ? g.after : g.before);
      if (ga.length) status.appendChild(h("span", "ap2-grouped", "grouped by " + ga.join(", ")));

      tabAnim.classList.toggle("ap2-on", state.view === "anim");
      tabData.classList.toggle("ap2-on", state.view === "data");
      stage.style.display = state.view === "anim" ? "" : "none";
      dotsEl.style.display = state.view === "anim" ? "" : "none";
      dataEl.style.display = state.view === "data" ? "" : "none";

      if (state.view === "data") {
        drawData();
      } else {
        var sameStep = (lastStep === state.step);
        if (!sameStep) resetTable();
        drawFrame(frame, sameStep);
        drawOthers(frame);
        lastStep = state.step;

        labelEl.textContent = frame.label || "";
        labelEl.className = "ap2-label ap2-phase-" + frame.phase;
        if (frame.error !== undefined) {
          labelEl.appendChild(h("pre", "ap2-error", frame.error));
        }

        var tab = (frame.phase === "after" || frame.phase === "collapse" ||
                   frame.phase === "columns" || frame.phase === "group")
          ? Core.table(s.after) : Core.table(s.before);
        var hidden = [];
        if (tab.hidden_rows > 0) hidden.push(tab.hidden_rows.toLocaleString("en-US") + " more row" + (tab.hidden_rows === 1 ? "" : "s"));
        if (tab.hidden_cols > 0) hidden.push(tab.hidden_cols + " more column" + (tab.hidden_cols === 1 ? "" : "s"));
        pillEl.textContent = hidden.length ? "Not drawn: " + hidden.join(", ") + ". Open the Data tab to see them." : "";
        pillEl.style.display = hidden.length ? "" : "none";

        notesEl.innerHTML = "";
        Core.arr(s.notes).forEach(function (n) { notesEl.appendChild(h("div", "ap2-note", n)); });

        dotsEl.innerHTML = "";
        fr.forEach(function (f, i) {
          var dot = h("button", "ap2-dot" + (i === state.frame ? " ap2-on" : ""));
          dot.type = "button";
          dot.title = f.phase;
          dot.setAttribute("aria-label", "Frame " + (i + 1) + ": " + f.phase);
          dot.addEventListener("click", function () { stop(); go(state.step, i); });
          dotsEl.appendChild(dot);
        });
      }

      var atStart = state.step === 0 && state.frame === 0;
      var atEnd = state.step === steps.length - 1 && state.frame === fr.length - 1;
      btnPrev.disabled = atStart;
      btnPrevStep.disabled = state.step === 0 && state.frame === 0;
      btnNext.disabled = atEnd;
      btnNextStep.disabled = state.step === steps.length - 1;
      btnRestart.disabled = atStart;
      btnPlay.textContent = state.playing ? "⏸ Pause" : (atEnd ? "▶ Replay" : "▶ Play");
    }

    function go(step, frame) {
      state.step = Math.max(0, Math.min(steps.length - 1, step));
      var n = frames[state.step].length;
      state.frame = Math.max(0, Math.min(n - 1, frame < 0 ? n - 1 : frame));
      draw();
    }
    function advance() {
      if (state.frame < frames[state.step].length - 1) { go(state.step, state.frame + 1); return true; }
      if (state.step < steps.length - 1) { go(state.step + 1, 0); return true; }
      return false;
    }
    function back() {
      if (state.frame > 0) go(state.step, state.frame - 1);
      else if (state.step > 0) go(state.step - 1, -1);
    }
    function nextStep() { if (state.step < steps.length - 1) go(state.step + 1, 0); }
    function prevStep() {
      if (state.frame > 0) go(state.step, 0); else go(state.step - 1, 0);
    }
    function play() {
      state.view = "anim";
      var fr = frames[state.step];
      if (state.step === steps.length - 1 && state.frame === fr.length - 1) go(0, 0);
      state.playing = true;
      draw();
      timer = setInterval(function () {
        if (!advance()) stop();
      }, BASE_MS / state.speed);
    }
    function stop() {
      if (timer) clearInterval(timer);
      timer = null;
      if (state.playing) { state.playing = false; draw(); }
    }

    rootEl.addEventListener("keydown", function (e) {
      if (e.target && /^(SELECT|INPUT|TEXTAREA)$/.test(e.target.tagName)) return;
      if (e.key === "ArrowRight") { stop(); e.shiftKey ? nextStep() : advance(); e.preventDefault(); }
      else if (e.key === "ArrowLeft") { stop(); e.shiftKey ? prevStep() : back(); e.preventDefault(); }
      else if (e.key === " ") { state.playing ? stop() : play(); e.preventDefault(); }
      else if (e.key === "Home") { stop(); go(0, 0); e.preventDefault(); }
    });

    applySpeed();
    go(0, 0);
    if (opts.autoplay) play();

    /* Handle for tests and for embedding pages. */
    var api = {
      go: function (s, f) { stop(); go(s, f); },
      play: play, pause: stop,
      state: function () {
        return { step: state.step, frame: state.frame, playing: state.playing,
                 steps: steps.length, frames: frames.map(function (f) { return f.length; }) };
      },
      /* The table as the reader sees it right now, read back from the DOM. */
      snapshot: function () {
        var head = [];
        Array.prototype.forEach.call(tableEl.querySelectorAll(".ap2-headrow > .ap2-cell"), function (c) {
          if (!/ap2-s-gone/.test(c.className)) head.push(c.getAttribute("data-col"));
        });
        var rows = [];
        Array.prototype.forEach.call(tableEl.querySelectorAll(".ap2-row:not(.ap2-headrow)"), function (r) {
          if (/ap2-r-gone/.test(r.className)) return;
          var cells = [];
          Array.prototype.forEach.call(r.querySelectorAll(":scope > .ap2-cell"), function (c) {
            if (!/ap2-s-gone/.test(c.className)) cells.push(/ap2-na/.test(c.className) ? null : c.getAttribute("data-text"));
          });
          rows.push(cells);
        });
        var others = [];
        Array.prototype.forEach.call(othersEl.querySelectorAll(".ap2-other"), function (box) {
          others.push({
            code: box.querySelector(".ap2-oname").textContent,
            cols: Array.prototype.map.call(box.querySelectorAll(".ap2-headrow > .ap2-cell"),
              function (c) { return c.getAttribute("data-col"); }),
            rows: Array.prototype.map.call(box.querySelectorAll(".ap2-row:not(.ap2-headrow)"), function (r) {
              return Array.prototype.map.call(r.querySelectorAll(":scope > .ap2-cell"), function (c) {
                return /ap2-na/.test(c.className) ? null : c.getAttribute("data-text");
              });
            }),
            states: Array.prototype.map.call(box.querySelectorAll(".ap2-row:not(.ap2-headrow)"),
              function (r) { return (/ap2-r-(\w+)/.exec(r.className) || [])[1]; })
          });
        });
        return { cols: head, rows: rows, others: others, label: labelEl.textContent,
                 status: status.textContent,
                 current: (code.querySelector(".ap2-current code") || {}).textContent };
      }
    };
    el.animatedplyr2 = api;
    return api;
  }

  root.Animatedplyr2 = { mount: mount };
})(typeof globalThis !== "undefined" ? globalThis : this);
