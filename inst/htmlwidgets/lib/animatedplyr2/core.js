/* =============================================================================
 * core.js -- step description -> animation frames
 *
 * Pure functions, no DOM. Given one step of the payload built in R
 * (R/payload.R), buildFrames() returns the ordered list of frames the player
 * draws. A frame is a complete picture of the table at one moment:
 *
 *   { phase, label,
 *     cols: [{ name, state, was }],
 *     rows: [{ key, state, g, badge, reason, cells: [{ text, state }] }],
 *     others: [{ code, dims, cols, rows, hidden_rows, hidden_cols }] }
 *
 * `others` is present for steps that read further tables (joins,
 * bind_rows): each is drawn beside the main table until the step's result.
 *
 * Row keys are stable across frames, which is what lets the player move a
 * row instead of redrawing it. Because this file has no DOM dependency it is
 * also loaded by the test suite (tests/testthat/test-frames.R) to check that
 * the frames tell the truth about the data.
 * ========================================================================== */
(function (root) {
  "use strict";

  function arr(x) {
    if (x === null || x === undefined) return [];
    return Array.isArray(x) ? x : [x];
  }

  function has(list, x) { return list.indexOf(x) >= 0; }

  /* A table from R: normalise single values that JSON unboxed. */
  function table(t) {
    if (!t) return { cols: [], types: [], rows: [], hidden_rows: 0, hidden_cols: 0 };
    return {
      cols: arr(t.cols),
      types: arr(t.types),
      rows: arr(t.rows).map(function (r) {
        return {
          id: r.id,
          g: (r.g === undefined ? null : r.g),
          cells: arr(r.cells),
          from: arr(r.from),
          n_from: r.n_from,
          mod: arr(r.mod),
          reason: r.reason || null
        };
      }),
      hidden_rows: t.hidden_rows || 0,
      hidden_cols: t.hidden_cols || 0
    };
  }

  function cellText(tab, row, col) {
    var i = tab.cols.indexOf(col);
    if (i < 0) return "";
    var v = row.cells[i];
    return (v === undefined) ? null : v;
  }

  function cols(names, stateOf) {
    return names.map(function (n) {
      var s = stateOf ? stateOf(n) : "normal";
      return (s && typeof s === "object") ? s : { name: n, state: s || "normal" };
    });
  }

  function label(step, phase, fallback) {
    var l = step.labels || {};
    return l[phase] || fallback || "";
  }

  /* Rows of `tab` drawn against a list of column names. */
  function drawRows(tab, rows, colNames, opts) {
    opts = opts || {};
    return rows.map(function (r, i) {
      return {
        key: opts.key ? opts.key(r, i) : "r" + r.id,
        state: opts.state ? opts.state(r, i) : "normal",
        g: opts.g ? opts.g(r, i) : r.g,
        badge: opts.badge ? opts.badge(r, i) : null,
        reason: opts.reason ? opts.reason(r, i) : null,
        cells: colNames.map(function (c) {
          return {
            text: cellText(tab, r, c),
            state: opts.cell ? opts.cell(r, c, i) : "normal"
          };
        })
      };
    });
  }

  /* ---- steps that keep row identity (filter, arrange, mutate, select...) -- */
  function rowwiseFrames(step) {
    var B = table(step.before), A = table(step.after);
    var ch = step.changes || {};
    var used = arr(ch.used), droppedCols = arr(ch.dropped_cols);
    var added = arr(ch.added_cols), modified = arr(ch.modified_cols);
    var renamed = arr(ch.renamed), afterGroups = arr((step.groups || {}).after);
    var frames = [];

    var bById = {};
    B.rows.forEach(function (r) { bById[r.id] = r; });

    /* Stable keys for output rows: the input row they came from. */
    var seen = {};
    var aKeys = A.rows.map(function (r) {
      if (!r.from.length) return "n" + r.id;
      var id = r.from[0], k = seen[id] || 0;
      seen[id] = k + 1;
      return k === 0 ? "r" + id : "r" + id + "_" + k;
    });
    var keptIds = {};
    A.rows.forEach(function (r) { if (r.from.length) keptIds[r.from[0]] = true; });
    var droppedRows = B.rows.filter(function (r) { return !keptIds[r.id]; });
    var survivors = B.rows.filter(function (r) { return keptIds[r.id]; });
    var isExtra = aKeys.map(function (k) { return k.charAt(0) === "n" || k.indexOf("_") > 0; });
    var orderChanged = isExtra.some(Boolean) ||
      survivors.map(function (r) { return "r" + r.id; }).join("|") !== aKeys.join("|");

    function gBefore(r) {
      if (r.from && r.from.length && bById[r.from[0]]) return bById[r.from[0]].g;
      return null;
    }

    frames.push({ phase: "before", label: label(step, "before"),
                  cols: cols(B.cols), rows: drawRows(B, B.rows, B.cols) });

    if (used.length && label(step, "focus")) {
      frames.push({
        phase: "focus", label: label(step, "focus"),
        cols: cols(B.cols, function (n) { return has(used, n) ? "used" : "normal"; }),
        rows: drawRows(B, B.rows, B.cols, {
          cell: function (r, c) { return has(used, c) ? "used" : "normal"; }
        })
      });
    }

    if (droppedRows.length || droppedCols.length) {
      var rowState = function (final) {
        return function (r) {
          if (keptIds[r.id]) return droppedRows.length ? "keep" : "normal";
          return final ? "gone" : "drop";
        };
      };
      var colState = function (final) {
        return function (n) {
          return has(droppedCols, n) ? (final ? "gone" : "drop") : "normal";
        };
      };
      var cellState = function (final) {
        return function (r, c) {
          return has(droppedCols, c) ? (final ? "gone" : "drop") : "normal";
        };
      };
      frames.push({
        phase: "mark", label: label(step, "mark"),
        cols: cols(B.cols, colState(false)),
        rows: drawRows(B, B.rows, B.cols, {
          state: rowState(false), cell: cellState(false),
          reason: function (r) { return keptIds[r.id] ? null : r.reason; }
        })
      });
      frames.push({
        phase: "remove", label: label(step, "remove", label(step, "mark")),
        cols: cols(B.cols, colState(true)),
        rows: drawRows(B, B.rows, B.cols, { state: rowState(true), cell: cellState(true) })
      });
    }

    var liveCols = B.cols.filter(function (n) { return !has(droppedCols, n); });

    if (orderChanged) {
      frames.push({
        phase: "reorder", label: label(step, "reorder", "Rows move into their new order"),
        cols: cols(liveCols),
        rows: A.rows.map(function (r, i) {
          var src = r.from.length ? bById[r.from[0]] : null;
          return {
            key: aKeys[i], state: isExtra[i] ? "new" : "normal",
            g: src ? src.g : null, badge: null, reason: null,
            cells: liveCols.map(function (c) {
              /* values are still the input's: only the order has changed */
              var t = src ? cellText(B, src, c) : cellText(A, r, c);
              return { text: t, state: "normal" };
            })
          };
        })
      });
    }

    var renamedTo = {};
    renamed.forEach(function (p) { renamedTo[p.to] = p.from; });
    var colsChange = added.length || modified.length || renamed.length || ch.cols_reordered;
    if (colsChange) {
      frames.push({
        phase: "columns", label: label(step, "columns", "Columns change"),
        cols: cols(A.cols, function (n) {
          if (has(added, n)) return "new";
          if (renamedTo[n]) return { name: n, state: "renamed", was: renamedTo[n] };
          if (has(modified, n)) return "modified";
          return "normal";
        }),
        rows: drawRows(A, A.rows, A.cols, {
          key: function (r, i) { return aKeys[i]; },
          g: ch.groups_changed ? gBefore : null,
          cell: function (r, c) {
            if (has(added, c)) return "new";
            if (has(r.mod, c)) return "changed";
            return "normal";
          }
        })
      });
    }

    if (ch.groups_changed) {
      frames.push({
        phase: "group", label: label(step, "group", "Grouping changes"),
        cols: cols(A.cols, function (n) { return has(afterGroups, n) ? "key" : "normal"; }),
        rows: drawRows(A, A.rows, A.cols, {
          key: function (r, i) { return aKeys[i]; },
          cell: function (r, c) { return has(afterGroups, c) ? "key" : "normal"; }
        })
      });
    }

    frames.push({
      phase: "after", label: label(step, "after"),
      cols: cols(A.cols),
      rows: drawRows(A, A.rows, A.cols, { key: function (r, i) { return aKeys[i]; } })
    });
    return frames;
  }

  /* ---- steps where many rows become one (summarise, count...) ------------- */
  function collapseFrames(step) {
    var B = table(step.before), A = table(step.after);
    var ch = step.changes || {};
    var used = arr(ch.used), keys = arr(ch.keys), added = arr(ch.added_cols);
    var frames = [];

    var groupOf = {};
    A.rows.forEach(function (r, j) {
      r.from.forEach(function (id) { groupOf[id] = j; });
    });
    var tint = function (r) { return groupOf[r.id] === undefined ? null : groupOf[r.id] + 1; };
    var keyCol = function (n) { return has(keys, n) ? "key" : "normal"; };

    frames.push({ phase: "before", label: label(step, "before"),
                  cols: cols(B.cols), rows: drawRows(B, B.rows, B.cols) });

    if (used.length && label(step, "focus")) {
      frames.push({
        phase: "focus", label: label(step, "focus"),
        cols: cols(B.cols, function (n) { return has(used, n) ? "used" : "normal"; }),
        rows: drawRows(B, B.rows, B.cols, {
          cell: function (r, c) { return has(used, c) ? "used" : "normal"; }
        })
      });
    }

    frames.push({
      phase: "group", label: label(step, "group", "Rows are split into groups"),
      cols: cols(B.cols, keyCol),
      rows: drawRows(B, B.rows, B.cols, {
        state: function () { return "member"; }, g: tint,
        cell: function (r, c) { return keyCol(c); }
      })
    });

    var gathered = B.rows.slice().sort(function (a, b) {
      var d = groupOf[a.id] - groupOf[b.id];
      return d !== 0 ? d : B.rows.indexOf(a) - B.rows.indexOf(b);
    });
    var moved = gathered.some(function (r, i) { return r !== B.rows[i]; });
    if (moved) {
      frames.push({
        phase: "gather", label: label(step, "gather", "Rows of the same group gather"),
        cols: cols(B.cols, keyCol),
        rows: drawRows(B, gathered, B.cols, {
          state: function () { return "member"; }, g: tint,
          cell: function (r, c) { return keyCol(c); }
        })
      });
    }

    var sKey = function (r, j) { return "s" + r.id; };
    frames.push({
      phase: "collapse", label: label(step, "collapse", "Each group becomes one row"),
      cols: cols(A.cols, function (n) {
        return has(keys, n) ? "key" : (has(added, n) ? "new" : "normal");
      }),
      rows: drawRows(A, A.rows, A.cols, {
        key: sKey, state: function () { return "new"; },
        g: function (r, j) { return j + 1; },
        badge: function (r) {
          return (r.n_from === undefined || r.n_from === null) ? null
            : r.n_from + (r.n_from === 1 ? " row" : " rows");
        },
        cell: function (r, c) {
          return has(keys, c) ? "key" : (has(added, c) ? "new" : "normal");
        }
      })
    });

    frames.push({
      phase: "after", label: label(step, "after"),
      cols: cols(A.cols), rows: drawRows(A, A.rows, A.cols, { key: sKey })
    });
    return frames;
  }

  function plainFrames(step) {
    var B = table(step.before);
    var frames = [{ phase: "before", label: label(step, "before"),
                    cols: cols(B.cols), rows: drawRows(B, B.rows, B.cols) }];
    if (step.kind === "error" || step.kind === "skipped") {
      frames[0].phase = step.kind;
      frames[0].label = step.kind === "error" ? "This step failed" : "This step did not run";
      frames[0].error = step.error || "";
      return frames;
    }
    if (step.kind === "source") {
      frames[0].phase = "source";
      return frames;
    }
    var A = table(step.after);
    frames.push({
      phase: "after", label: label(step, "after"),
      cols: cols(A.cols),
      rows: drawRows(A, A.rows, A.cols, { key: function (r) { return "a" + r.id; } })
    });
    return frames;
  }

  /* ---- the other tables of a join or bind_rows ---------------------------- */
  var OTHER_ROW = { match: "keep", "new": "new", unused: "unused" };

  /* Plain in the first frame, then with the matching columns and each row's
     fate marked; gone in the last frame, which shows the result alone. */
  function otherTables(step, phase, isFirst) {
    if (phase === "after" || phase === "error" || phase === "skipped") return [];
    return arr(step.others).map(function (o, k) {
      var T = table(o.table), keys = arr(o.keys);
      var raw = arr((o.table || {}).rows);
      var colState = function (n) { return (!isFirst && has(keys, n)) ? "key" : "normal"; };
      return {
        code: o.code, dims: arr(o.dims),
        hidden_rows: T.hidden_rows, hidden_cols: T.hidden_cols,
        cols: cols(T.cols, colState),
        rows: drawRows(T, T.rows, T.cols, {
          key: function (r) { return "o" + k + "_" + r.id; },
          state: function (r, i) {
            return isFirst ? "normal" : (OTHER_ROW[raw[i].state] || "normal");
          },
          g: function () { return null; },
          cell: function (r, c) { return colState(c); }
        })
      };
    });
  }

  function buildFrames(step) {
    var frames = step.kind === "rowwise" ? rowwiseFrames(step)
      : step.kind === "collapse" ? collapseFrames(step)
      : plainFrames(step);
    if (arr(step.others).length) {
      frames.forEach(function (f, i) { f.others = otherTables(step, f.phase, i === 0); });
    }
    return frames;
  }

  /* What a frame shows, as plain text: visible columns and visible rows. */
  function visible(frame) {
    var keep = [];
    frame.cols.forEach(function (c, i) { if (c.state !== "gone") keep.push(i); });
    return {
      cols: keep.map(function (i) { return frame.cols[i].name; }),
      rows: frame.rows
        .filter(function (r) { return r.state !== "gone"; })
        .map(function (r) { return keep.map(function (i) { return r.cells[i].text; }); })
    };
  }

  root.AnimatedplyrCore = {
    buildFrames: buildFrames, visible: visible, table: table, arr: arr
  };
})(typeof globalThis !== "undefined" ? globalThis : this);
