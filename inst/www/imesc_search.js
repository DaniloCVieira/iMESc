// Global search of the iMESc tools: sidebar box + Ctrl+K. Index: window.imescSearchIndex
// (inst/R/module16_search.R). Runs entirely in the browser.
(function () {
  "use strict";
  var IDX = window.imescSearchIndex || [];
  var RECENT_KEY = "imesc_search_recent";
  var SUGGEST = ["Create Datalist", "Use example data", "Transformations", "MDS (nMDS)", "RDA",
                 "Train a supervised model", "Interpolation", "Diversity indices"];
  var state = { items: [], sel: 0, open: false, floating: false, busy: false };

  // ---------- text helpers ----------
  function norm(s) {
    return String(s || "").toLowerCase().normalize("NFD").replace(/[̀-ͯ]/g, "")
      .replace(/[^a-z0-9.+\- ]+/g, " ").replace(/\s+/g, " ").trim();
  }
  function esc(s) {
    return String(s).replace(/[&<>"']/g, function (c) {
      return { "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;", "'": "&#39;" }[c];
    });
  }
  // Damerau-Levenshtein distance, stopped early above max
  function dist(a, b, max) {
    if (Math.abs(a.length - b.length) > max) return max + 1;
    var d = [], i, j;
    for (i = 0; i <= a.length; i++) { d[i] = [i]; }
    for (j = 0; j <= b.length; j++) { d[0][j] = j; }
    for (i = 1; i <= a.length; i++) {
      var rowMin = max + 1;
      for (j = 1; j <= b.length; j++) {
        var c = a[i - 1] === b[j - 1] ? 0 : 1;
        d[i][j] = Math.min(d[i - 1][j] + 1, d[i][j - 1] + 1, d[i - 1][j - 1] + c);
        if (i > 1 && j > 1 && a[i - 1] === b[j - 2] && a[i - 2] === b[j - 1]) d[i][j] = Math.min(d[i][j], d[i - 2][j - 2] + 1);
        if (d[i][j] < rowMin) rowMin = d[i][j];
      }
      if (rowMin > max) return max + 1;
    }
    return d[a.length][b.length];
  }

  // pre-processed fields of each entry
  IDX.forEach(function (e) {
    e._name = norm(e.name);
    e._nameW = e._name.split(" ");
    e._kw = norm(e.kw + " " + e.path).split(" ");
    e._desc = norm(e.desc);
  });

  // score of one query token in one entry (0 = no match)
  function tokenScore(t, e) {
    if (e._name.indexOf(t) === 0) return 100;
    for (var i = 0; i < e._nameW.length; i++) { if (e._nameW[i].indexOf(t) === 0) return 80; }
    if (e._name.indexOf(t) > 0) return 60;
    for (i = 0; i < e._kw.length; i++) { if (e._kw[i].indexOf(t) === 0) return 50; }
    if (t.length >= 4 && e._desc.indexOf(t) >= 0) return 30;
    // typos: 1 edit for 4-6 letters, 2 edits from 7 letters
    if (t.length >= 4) {
      var max = t.length >= 7 ? 2 : 1, words = e._nameW.concat(e._kw);
      for (i = 0; i < words.length; i++) {
        var w = words[i];
        if (w.length < 3) continue;
        var cut = w.substring(0, Math.max(t.length, Math.min(w.length, t.length + 1)));
        if (dist(t, cut, max) <= max || dist(t, w, max) <= max) return i < e._nameW.length ? 40 : 25;
      }
    }
    return 0;
  }
  function recent() {
    try { return JSON.parse(localStorage.getItem(RECENT_KEY) || "[]"); } catch (err) { return []; }
  }
  function pushRecent(id) {
    try {
      var r = recent().filter(function (x) { return x !== id; });
      r.unshift(id);
      localStorage.setItem(RECENT_KEY, JSON.stringify(r.slice(0, 6)));
    } catch (err) { /* storage blocked: no recents */ }
  }
  function search(q) {
    var toks = norm(q).split(" ").filter(function (t) { return t.length > 0; });
    if (!toks.length) return null;
    var rec = recent(), out = [];
    IDX.forEach(function (e) {
      var s = 0;
      for (var i = 0; i < toks.length; i++) {
        var ts = tokenScore(toks[i], e);
        if (!ts) return;
        s += ts;
      }
      if (rec.indexOf(e.id) >= 0) s += 15;
      s -= e.path.split("›").length; // shallower destinations first on ties
      out.push({ e: e, s: s });
    });
    out.sort(function (a, b) { return b.s - a.s; });
    return out.slice(0, 14).map(function (x) { return x.e; });
  }

  // ---------- panel ----------
  var $panel = null;
  function panel() {
    if (!$panel) {
      $panel = $('<div id="imesc_search_panel" role="listbox"></div>').appendTo("body");
      $panel.on("mousedown", function (ev) { ev.preventDefault(); }); // keep focus in the input
      $panel.on("click", ".iss-item", function () { go(state.items[+$(this).attr("data-i")]); });
      $panel.on("click", ".iss-help", function (ev) {
        ev.stopPropagation();
        openHelp(state.items[+$(this).closest(".iss-item").attr("data-i")]);
      });
      $panel.on("click", ".iss-findhelp", function () {
        var q = $("#imesc_search_input").val();
        window.open("https://danilocvieira.github.io/iMESc_help/#:~:text=" + encodeURIComponent(q), "_blank");
        close();
      });
      $panel.on("mousemove", ".iss-item", function () { select(+$(this).attr("data-i"), false); });
    }
    return $panel;
  }
  function mark(text, q) {
    var toks = norm(q).split(" ").filter(function (t) { return t.length > 1; });
    var h = esc(text);
    if (!toks.length) return h;
    var plain = norm(text);
    // mark on the accent-free copy, same positions as the original (same length after NFD strip in most names)
    if (plain.length !== text.length) return h;
    var marks = new Array(text.length).fill(false);
    toks.forEach(function (t) {
      var k = plain.indexOf(t);
      while (k >= 0) { for (var i = k; i < k + t.length; i++) marks[i] = true; k = plain.indexOf(t, k + t.length); }
    });
    var out = "", inside = false;
    for (var i = 0; i < text.length; i++) {
      if (marks[i] && !inside) { out += "<b>"; inside = true; }
      if (!marks[i] && inside) { out += "</b>"; inside = false; }
      out += esc(text[i]);
    }
    return out + (inside ? "</b>" : "");
  }
  function render(q) {
    var list = search(q), html = "", rec = recent();
    if (list === null) {
      var r = rec.map(function (id) { return IDX[id - 1]; }).filter(Boolean);
      var sug = SUGGEST.map(function (n) { return IDX.filter(function (e) { return e.name === n; })[0]; })
        .filter(function (e) { return e && r.indexOf(e) < 0; });
      list = r.concat(sug).slice(0, 10);
      state.items = list;
      if (r.length) html += '<div class="iss-group">Recent</div>';
      list.forEach(function (e, i) {
        if (i === r.length) html += '<div class="iss-group">Suggestions</div>';
        html += item(e, i, "");
      });
    } else {
      state.items = list;
      var last = null;
      list.forEach(function (e, i) {
        if (e.group !== last) { html += '<div class="iss-group">' + esc(e.group) + "</div>"; last = e.group; }
        html += item(e, i, q);
      });
      html += '<div class="iss-findhelp"><i class="fas fa-book-open"></i> Find “' + esc(q) + '” in the help</div>';
      if (!list.length) html = '<div class="iss-empty">No tool found for “' + esc(q) + '”.</div>' + html;
    }
    html += '<div class="iss-foot"><span>↑↓ navigate</span><span>Enter open</span><span>Ctrl+Enter help</span><span>Esc close</span></div>';
    panel().html(html);
    select(0, false);
    place();
  }
  function item(e, i, q) {
    return '<div class="iss-item" data-i="' + i + '" role="option">' +
      '<div class="iss-main"><div class="iss-name">' + mark(e.name, q) + '</div>' +
      '<div class="iss-path">' + esc(e.path) + '</div>' +
      '<div class="iss-desc">' + esc(e.desc) + '</div></div>' +
      (e.help ? '<span class="iss-help" title="Open this topic in the iMESc help">?</span>' : "") + "</div>";
  }
  function select(i, scroll) {
    if (!state.items.length) return;
    state.sel = Math.max(0, Math.min(i, state.items.length - 1));
    var $it = panel().find(".iss-item").removeClass("iss-on").eq(state.sel).addClass("iss-on");
    if (scroll !== false && $it.length) $it[0].scrollIntoView({ block: "nearest" });
  }
  function place() {
    var $in = $("#imesc_search_input"), r = $in[0].getBoundingClientRect();
    var w = Math.min(480, window.innerWidth - 16);
    var left = state.floating ? (window.innerWidth - w) / 2 : Math.max(8, Math.min(r.left, window.innerWidth - w - 8));
    var top = r.bottom + 6;
    panel().css({ left: left, top: top, width: w, maxHeight: Math.max(160, window.innerHeight - top - 12) }).show();
    state.open = true;
  }
  function close() {
    if ($panel) $panel.hide();
    state.open = false;
    if (state.floating) unfloat();
  }

  // floating box when the sidebar is collapsed
  function float() {
    var $box = $("#imesc_search_box");
    $box.data("home", $box.parent()).appendTo("body").addClass("imesc-search-floating");
    state.floating = true;
  }
  function unfloat() {
    var $box = $("#imesc_search_box"), home = $box.data("home");
    $box.removeClass("imesc-search-floating");
    if (home) $box.appendTo(home);
    state.floating = false;
  }
  function focusSearch() {
    if ($("body").hasClass("sidebar-collapse") && !state.floating) float();
    var $in = $("#imesc_search_input");
    $in.focus().select();
    render($in.val());
  }

  // ---------- navigation ----------
  function waitFor(fn, timeout) {
    return new Promise(function (resolve, reject) {
      var t0 = Date.now();
      (function poll() {
        var r = fn();
        if (r) return resolve(r);
        if (Date.now() - t0 > (timeout || 12000)) return reject(new Error("timeout"));
        setTimeout(poll, 120);
      })();
    });
  }
  function visible($el) { return $el && $el.length && $el.is(":visible") ? $el : null; }
  // #disable_tool (a navbar ul with no height, so not ":visible") is hidden by shinyjs once a Datalist exists
  function hasData() { var $d = $("#disable_tool"); return !$d.length || $d.css("display") === "none"; }
  function toast(html, type) {
    var $t = $('<div class="iss-toast ' + (type || "") + '">' + html + "</div>").appendTo("body");
    setTimeout(function () { $t.addClass("iss-toast-out"); }, 5200);
    setTimeout(function () { $t.remove(); }, 6000);
  }
  function flash($el) {
    if (!$el || !$el.length) return;
    $el.removeClass("iss-flash");
    void $el[0].offsetWidth;
    $el.addClass("iss-flash");
    setTimeout(function () { $el.removeClass("iss-flash"); }, 1900);
  }
  var steps = {
    menu: function (s) {
      var $a = $('.sidebar-menu a[data-value="' + s.v + '"]').first();
      if (!$a.length) return Promise.reject(new Error("menu " + s.v));
      var $tree = $a.closest("li.treeview");
      if ($tree.length && !$tree.hasClass("menu-open")) $tree.children("a").first().trigger("click");
      $a.trigger("click");
      return waitFor(function () { return visible($("#shiny-tab-" + s.v)); }).then(function ($p) { return $p; });
    },
    tab: function (s) {
      var find = function () { return visible($(s.sel).find('a[data-value="' + s.v + '"]').first()) ||
                                      visible($(s.sel + ' a[data-value="' + s.v + '"]').first()); };
      return waitFor(find)
        .then(function ($a) {
          $a.tab("show");
          $a.trigger("click");
          // a module drawn for the first time can select its first tab just after: show the tab again
          var t0 = Date.now();
          (function recheck() {
            var $b = find();
            if ($b && !$b.parent().hasClass("active")) { $b.tab("show"); $b.trigger("click"); }
            if (Date.now() - t0 < 3000) setTimeout(recheck, 300);
          })();
          var target = $a.attr("href");
          return waitFor(function () { return visible($(target)); }, 6000).catch(function () { return $a; });
        });
    },
    text: function (s) {
      return waitFor(function () {
        var $a = $(s.sel).find("a").filter(function () { return $(this).text().indexOf(s.v) >= 0; }).first();
        return visible($a);
      }).then(function ($a) {
        $a.tab("show");
        $a.trigger("click");
        return waitFor(function () { return visible($($a.attr("href"))); }, 6000).catch(function () { return $a; });
      });
    },
    picker: function (s) {
      return waitFor(function () { return $("#" + s.id).length ? $("#" + s.id) : null; }).then(function ($sel) {
        if ($sel.val() !== s.v) {
          $sel.val(s.v);
          if ($sel.selectpicker) $sel.selectpicker("refresh");
          $sel.trigger("change").trigger("changed.bs.select");
        }
        return $sel.closest(".form-group, .shiny-input-container");
      });
    },
    click: function (s) {
      return waitFor(function () { return $(s.sel).length ? $(s.sel) : null; }).then(function ($b) {
        $b.first().trigger("click");
        return null;
      });
    }
  };
  function go(e) {
    if (!e || state.busy) return;
    close();
    $("#imesc_search_input").val("").blur();
    pushRecent(e.id);
    if (!e.steps || !e.steps.length) { openHelp(e, true); return; }
    if (e.data && !hasData()) {
      // still open the module (only its menu: the tabs are not drawn without a Datalist), then explain
      var menu = e.steps.filter(function (s) { return s.t === "menu"; })[0];
      (menu ? steps.menu(menu) : Promise.resolve()).catch(function () {}).then(function () {
        toast("<b>" + esc(e.name) + "</b> needs a Datalist. Create one with the <b>+</b> button (Pre-processing tools, top bar), from your files or the example data.", "iss-warn");
        var $c = $("#preproc-create_datalist");
        flash($c.closest(".btn, button, a").length ? $c.closest(".btn, button, a") : $c);
      });
      return;
    }
    state.busy = true;
    $("body").addClass("iss-busy");
    var last = null, p = Promise.resolve();
    e.steps.forEach(function (s) {
      p = p.then(function () { return steps[s.t](s); }).then(function (r) { if (r) last = r; });
    });
    p.then(function () {
      if (last && last.length) {
        if (last[0].scrollIntoView) last[0].scrollIntoView({ block: "nearest" });
        flash(last);
      }
    }).catch(function () {
      toast("Could not open <b>" + esc(e.name) + "</b> automatically. Path: " + esc(e.path) + ".", "iss-warn");
    }).then(function () {
      state.busy = false;
      $("body").removeClass("iss-busy");
    });
  }
  function openHelp(e, fromGo) {
    if (!e) return;
    window.open(e.help || "https://danilocvieira.github.io/iMESc_help/", "_blank");
    if (!fromGo) close();
  }

  // ---------- events ----------
  $(document).on("input", "#imesc_search_input", function () { render(this.value); });
  $(document).on("focus", "#imesc_search_input", function () { render(this.value); });
  $(document).on("blur", "#imesc_search_input", function () { setTimeout(close, 120); });
  $(document).on("keydown", "#imesc_search_input", function (ev) {
    if (ev.key === "ArrowDown") { select(state.sel + 1); ev.preventDefault(); }
    else if (ev.key === "ArrowUp") { select(state.sel - 1); ev.preventDefault(); }
    else if (ev.key === "Enter") {
      var e = state.items[state.sel];
      if (ev.ctrlKey || ev.metaKey) openHelp(e); else go(e);
      ev.preventDefault();
    } else if (ev.key === "Escape") { this.value = ""; close(); this.blur(); }
  });
  $(document).on("keydown", function (ev) {
    var typing = /^(input|textarea|select)$/i.test(ev.target.tagName) || ev.target.isContentEditable;
    if ((ev.ctrlKey || ev.metaKey) && (ev.key === "k" || ev.key === "K")) { ev.preventDefault(); focusSearch(); }
    else if (ev.key === "/" && !typing) { ev.preventDefault(); focusSearch(); }
  });
  $(window).on("resize", function () { if (state.open) place(); });

  // self test (browser console): imescSearch.selfTest() visits every entry and lists the failures
  window.imescSearch = {
    index: IDX,
    search: search,
    go: go,
    selfTest: function () {
      var fails = [], i = 0;
      return new Promise(function (resolve) {
        (function next() {
          if (i >= IDX.length) { console.log("search self test:", fails.length, "failures", fails); resolve(fails); return; }
          var e = IDX[i++];
          if (!e.steps.length || e.steps.some(function (s) { return s.t === "click"; })) return next();
          var p = Promise.resolve();
          e.steps.forEach(function (s) { p = p.then(function () { return steps[s.t](s); }); });
          p.catch(function (err) { fails.push(e.name + ": " + err.message); }).then(function () { setTimeout(next, 300); });
        })();
      });
    }
  };
})();
