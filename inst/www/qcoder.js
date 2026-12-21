
var qcoderHeld = null;

function qcoderClear() {
  qcoderHeld = null;
  if (window.CSS && CSS.highlights) CSS.highlights.delete('qcoder-held');
  Shiny.setInputValue('sel', null);
}

$(document).on('mouseup', function(e) {
  var sel = window.getSelection();
  var box = document.getElementById('doc_view');
  if (!box) return;

  if (!sel || sel.rangeCount === 0 || sel.isCollapsed) {
    if (box.contains(e.target)) qcoderClear();
    return;
  }

  var range = sel.getRangeAt(0);
  if (!box.contains(range.commonAncestorContainer)) return;

  var pre = range.cloneRange();
  pre.selectNodeContents(box);
  pre.setEnd(range.startContainer, range.startOffset);
  var before = Array.from(pre.toString()).length;
  var len    = Array.from(range.toString()).length;

  qcoderHeld = range.cloneRange();
  if (window.CSS && CSS.highlights) CSS.highlights.set('qcoder-held', new Highlight(qcoderHeld));

  Shiny.setInputValue('sel', {start: before + 1, end: before + len}, {priority: 'event'});

  // Jump to the code box after highlighting, so you can type a code straight away. NOT while the
  // "Interview questions" part is open: jumping there would scroll the side bar back to the top.
  var qm = document.getElementById('qm_script');
  var fold = qm && qm.closest('.accordion-collapse');
  var marking = fold && fold.classList.contains('show');
  if (!marking) $('#new_code').focus();
});

$(document).on('keydown', '#new_code', function(e) {
  if (e.key === 'Enter') {
    e.preventDefault();
    Shiny.setInputValue('new_code', this.value);
    $('#add_code').click();
  }
});

$(document).on('click', '#add_code', function() {
  $('#new_code').focus();
});

Shiny.addCustomMessageHandler('clear_sel', function(x) {
  window.getSelection().removeAllRanges();
  qcoderClear();
});

var qcoderSegs = [], qcoderNames = [];
var QCODER_RGB = '73, 172, 87';   // IPA green
var QCODER_ALPHA = 0.15;          // opacity of EACH code's highlight
var QCODER_AI_RGB = '242, 101, 41';   // IPA red-orange: quotes coded by the AI that nobody has accepted yet

function qcoderPaint() {
  qcoderIdx = null;
  if (!(window.CSS && CSS.highlights)) return;
  qcoderNames.forEach(function(n) { CSS.highlights.delete(n); });
  qcoderNames = [];
  var st = document.getElementById('qcoder-hl-style');
  if (!st) { st = document.createElement('style'); st.id = 'qcoder-hl-style'; document.head.appendChild(st); }
  st.textContent = '';
  var box = document.getElementById('doc_view'), node = box && box.firstChild;
  if (!node || node.nodeType !== 3) return;
  var idx = [0];
  for (var ch of node.nodeValue) idx.push(idx[idx.length - 1] + ch.length);
  qcoderIdx = idx; 
  // the highlight colours come from the theme (R/theme.R), so they differ between light and dark mode
  var cs = getComputedStyle(document.documentElement);
  var colour = function(what, rgb0, alpha0) {
    return 'rgba(' + (cs.getPropertyValue('--qcoder-' + what + '-rgb').trim() || rgb0) + ',' +
                     (cs.getPropertyValue('--qcoder-' + what + '-alpha').trim() || alpha0) + ')';
  };
  var colCode = colour('hl', QCODER_RGB, QCODER_ALPHA), colAi = colour('ai', QCODER_AI_RGB, QCODER_ALPHA);
  var colQ = colour('q', QCODER_Q_RGB, 0.35), colNone = colour('none', '160,160,160', 0.28);
  var n = idx.length - 1, css = '';
  qcoderSegs.forEach(function(s) {
    var a = Math.max(0, s.start - 1), b = Math.min(n, s.end);
    if (b <= a) return;
    var r = new Range(); r.setStart(node, idx[a]); r.setEnd(node, idx[b]);
    var name = 'qcoder-c' + s.id;
    CSS.highlights.set(name, new Highlight(r));
    qcoderNames.push(name);
    var col = (s.status && s.status !== 'accepted') ? colAi : colCode;   // unreviewed quotes: orange
    css += '::highlight(' + name + '){background-color:' + col + ';}';
  });
  qcoderQs.forEach(function(q, i) {         // marked interview questions: violet and underlined
    var a = Math.max(0, q.start - 1), b = Math.min(n, q.end);
    if (b <= a) return;
    var r = new Range(); r.setStart(node, idx[a]); r.setEnd(node, idx[b]);
    var name = 'qcoder-q' + i;
    CSS.highlights.set(name, new Highlight(r));
    qcoderNames.push(name);
    css += q.none                               // text marked "Not under any question": grey, dotted underline
      ? '::highlight(' + name + '){background-color:' + colNone + ';text-decoration:underline dotted;}'
      : '::highlight(' + name + '){background-color:' + colQ + ';text-decoration:underline;}';
  });
  css += '::highlight(qcoder-held){background-color:' + colour('held', '132, 208, 212', 0.40) + ';}';   // the text you have selected
  st.textContent = css;
}

var qcoderQs = [];                          // marked interview questions in the open document
var QCODER_Q_RGB = '150, 120, 255';         // violet
Shiny.addCustomMessageHandler('paint_questions', function(x) {
  qcoderQs = (x.start || []).map(function(s, i) { return {start: s, end: x.end[i], label: x.label[i], none: x.none ? x.none[i] : false}; });
  qcoderPaint();
});

Shiny.addCustomMessageHandler('paint_codes', function(x) {
  qcoderSegs = (x.start || []).map(function(s, i) {
    var st = x.status ? x.status[i] : 'accepted';
    var lab = x.label ? x.label[i] : x.code[i];
    if (st && st !== 'accepted') lab += ' [' + st + ']';          // the hover box says when a quote is unreviewed
    return {id: x.id[i], code: x.code[i], label: lab, status: st, start: s, end: x.end[i]};  });
  qcoderPaint();
});

$(function() {   // repaint when the viewer text changes (switching files)
  var box = document.getElementById('doc_view');
  if (box) new MutationObserver(qcoderPaint).observe(box, {childList: true, characterData: true, subtree: true});
});

var qcoderIdx = null, qcoderTip = null;

function qcoderHideTip() { if (qcoderTip) qcoderTip.style.display = 'none'; }

var qcoderLastPos = null;

$(document).on('mousemove', '#doc_view', function(e) {
  qcoderLastPos = null;
  var node = this.firstChild;
  if (!node || node.nodeType !== 3 || !qcoderIdx || (qcoderSegs.length === 0 && qcoderQs.length === 0)) { qcoderHideTip(); return; }

  var off = null;   // caret position nearest the pointer (Chromium vs Firefox API)
  if (document.caretPositionFromPoint) {
    var p = document.caretPositionFromPoint(e.clientX, e.clientY);
    if (p && p.offsetNode === node) off = p.offset;
  } else if (document.caretRangeFromPoint) {
    var rg = document.caretRangeFromPoint(e.clientX, e.clientY);
    if (rg && rg.startContainer === node) off = rg.startOffset;
  }
  if (off === null) { qcoderHideTip(); return; }

  var lo = 0, hi = qcoderIdx.length - 1;   // UTF-16 offset -> code-point index
  while (lo < hi) { var mid = (lo + hi) >> 1; if (qcoderIdx[mid] < off) lo = mid + 1; else hi = mid; }
  var hit = null;
  [lo, lo - 1].forEach(function(c) {       // pointer must really be over that character
    if (hit !== null || c < 0 || c >= qcoderIdx.length - 1) return;
    var r = new Range(); r.setStart(node, qcoderIdx[c]); r.setEnd(node, qcoderIdx[c + 1]);
    var b = r.getBoundingClientRect();
    if (e.clientX >= b.left && e.clientX <= b.right && e.clientY >= b.top && e.clientY <= b.bottom) hit = c;
  });
  if (hit === null) { qcoderHideTip(); return; }

  var pos = hit + 1, names = [];           // 1-based, matches char_start / char_end
  qcoderLastPos = pos;
  qcoderSegs.forEach(function(s) {
    if (s.start <= pos && pos <= s.end && names.indexOf(s.label) < 0) names.push(s.label);  });
  qcoderQs.forEach(function(q) {
    if (q.start <= pos && pos <= q.end && names.indexOf(q.label) < 0) names.push(q.label);  });
  if (names.length === 0) { qcoderHideTip(); return; }

  if (!qcoderTip) {
    qcoderTip = document.createElement('div');
    qcoderTip.style.cssText = 'position:fixed;z-index:2000;pointer-events:none;background:#155240;color:#fff;border:1px solid #49ac57;' +
      'padding:4px 8px;border-radius:4px;font-size:13px;line-height:1.4;white-space:pre;';
    document.body.appendChild(qcoderTip);
  }
  qcoderTip.textContent = names.join(String.fromCharCode(10));
  qcoderTip.style.left = (e.clientX + 12) + 'px';
  qcoderTip.style.top  = (e.clientY + 16) + 'px';
  qcoderTip.style.display = 'block';
});

$(document).on('mouseleave mousedown', '#doc_view', qcoderHideTip);

$(document).on('click', '#pick_code', function() {
  var v = $(this).val();
  if (!v) return;
  Shiny.setInputValue('pick_code_click', v, {priority: 'event'});
  this.selectedIndex = -1;    // clear it, so clicking the same code again still works
});


// ---- Save project: writes a project FOLDER: project.rds plus readable .csv copies (see R/export.R). ----
// Chrome and Edge can write into a folder you choose, and later Saves update the same folder.
// Other browsers cannot, so they download the same files as one .zip.
var qcoderDirHandle = null;

$(document).on('click', '#save_project', async function(e) {
  if (e.shiftKey) qcoderDirHandle = null;           // Shift+click = pick a different folder
  if (window.showDirectoryPicker && !qcoderDirHandle) {
    try {
      qcoderDirHandle = await window.showDirectoryPicker({mode: 'readwrite', id: 'qcoder-project'});
    } catch (err) {
      if (err && err.name === 'AbortError') return;      // you closed the window: do nothing
      console.warn('Folder window unavailable, using a .zip download:', err);
      qcoderDirHandle = null;                            // anything else: fall back to a .zip
    }
  }
  Shiny.setInputValue('save_request', Date.now(), {priority: 'event'});
});

function qcoderBytes(b64) {
  var bin = atob(b64), bytes = new Uint8Array(bin.length);
  for (var i = 0; i < bin.length; i++) bytes[i] = bin.charCodeAt(i);
  return bytes;
}

Shiny.addCustomMessageHandler('save_data', async function(x) {
  if (qcoderDirHandle) {
    try {
      for (var i = 0; i < x.files.length; i++) {
        var fh = await qcoderDirHandle.getFileHandle(x.files[i].name, {create: true});
        var w = await fh.createWritable();
        await w.write(qcoderBytes(x.files[i].b64));
        await w.close();
      }
      Shiny.setInputValue('save_done', {how: 'folder', where: qcoderDirHandle.name, n: x.files.length}, {priority: 'event'});
      return;
    } catch (err) {                                   // permission lost or a file is open elsewhere: fall back to a .zip
      console.warn('Could not write into the folder, using a .zip download:', err);
      qcoderDirHandle = null;
    }
  }
  var a = document.createElement('a');
  a.href = URL.createObjectURL(new Blob([qcoderBytes(x.zip)]));
  a.download = x.zip_name;
  document.body.appendChild(a); a.click(); a.remove();
  Shiny.setInputValue('save_done', {how: 'zip', where: x.zip_name, n: x.files.length}, {priority: 'event'});
});

// ---- Hold the exact text of a coded segment (start/end are 1-based, as in the table) ----
Shiny.addCustomMessageHandler('hold_range', function(x) {
  var box = document.getElementById('doc_view'), node = box && box.firstChild;
  if (!node || node.nodeType !== 3 || !qcoderIdx) return;
  var n = qcoderIdx.length - 1, a = Math.max(0, x.start - 1), b = Math.min(n, x.end);
  if (b <= a) return;
  var r = new Range(); r.setStart(node, qcoderIdx[a]); r.setEnd(node, qcoderIdx[b]);
  qcoderHeld = r;
  if (window.CSS && CSS.highlights) CSS.highlights.set('qcoder-held', new Highlight(r));
  Shiny.setInputValue('sel', {start: x.start, end: x.end}, {priority: 'event'});
});
 
// ---- "Go to text": wait until the right document is painted, select the quote, scroll to it ----
Shiny.addCustomMessageHandler('goto_quote', function(x) {
  var tries = 0;
  (function wait() {
    var box = document.getElementById('doc_view');
    var ready = box && qcoderIdx && box.firstChild && box.firstChild.nodeType === 3 && qcoderIdx.length - 1 === x.n;
    if (!ready) { if (++tries < 40) setTimeout(wait, 150); return; }
    Shiny.setInputValue('hl_pos', {pos: x.start}, {priority: 'event'});
    Shiny.setInputValue('hl_codesel', x.id, {priority: 'event'});
    setTimeout(function() {
      var node = box.firstChild, a = Math.max(0, x.start - 1);
      var r = new Range(); r.setStart(node, qcoderIdx[a]); r.setEnd(node, qcoderIdx[Math.min(qcoderIdx.length - 1, x.end)]);
      var rect = r.getBoundingClientRect();
      for (var p = box; p; p = p.parentElement) {          // scroll the nearest scrolling box so the quote sits in the upper third
        var oy = getComputedStyle(p).overflowY;
        if (p.scrollHeight > p.clientHeight + 2 && (oy === 'auto' || oy === 'scroll')) {
          p.scrollTop += rect.top - p.getBoundingClientRect().top - p.clientHeight / 3;
          break;
        }
      }
      rect = r.getBoundingClientRect();
      if (rect.top < 0 || rect.top > window.innerHeight) window.scrollBy(0, rect.top - window.innerHeight / 3);
    }, 250);
  })();
});

// ---- A plain click (no drag) on the text: tell the server which character was clicked ----
var qcoderDown = null;
$(document).on('mousedown', '#doc_view', function(e) { qcoderDown = [e.clientX, e.clientY]; });

$(document).on('click', '#doc_view', function(e) {
  if (e.originalEvent && e.originalEvent.detail > 1) return;      // double/triple click selects a word or line
  if (qcoderDown && (Math.abs(e.clientX - qcoderDown[0]) > 4 ||
                     Math.abs(e.clientY - qcoderDown[1]) > 4)) return;   // the mouse moved: it was a drag
  var sel = window.getSelection();
  if (sel && !sel.isCollapsed) return;
  Shiny.setInputValue('hl_pos', {pos: qcoderLastPos}, {priority: 'event'});
});


// ---- Theme arrow in the codebook: collapse / expand (capture phase, so the row is not selected) ----
document.addEventListener('click', function(e) {
  var a = e.target.closest && e.target.closest('.qc-arrow');
  if (a) {
    e.stopPropagation();
    Shiny.setInputValue('toggle_theme', a.getAttribute('data-theme'), {priority: 'event'});
    return;
  }
  var t = e.target.closest && e.target.closest('.th-arrow');          // arrow in the Theme hierarchy panel
  if (t) {
    e.stopPropagation();
    Shiny.setInputValue('toggle_th', t.getAttribute('data-id'), {priority: 'event'});
  }
}, true);


// ---- Autosave inside the browser (IndexedDB, same browser only) + unsaved-changes warning ----
var qcoderDb = null;
function qcoderOpenDb(cb) {
  if (qcoderDb) { cb(qcoderDb); return; }
  if (!window.indexedDB) return;
  var req = indexedDB.open('qcoder', 1);
  req.onupgradeneeded = function() { req.result.createObjectStore('autosave'); };
  req.onsuccess = function() { qcoderDb = req.result; cb(qcoderDb); };
  req.onerror = function() { console.warn('Autosave unavailable:', req.error); };
}
 
Shiny.addCustomMessageHandler('autosave_put', function(x) {      // R sends a snapshot; keep the latest one
  qcoderOpenDb(function(db) {
    var tx = db.transaction('autosave', 'readwrite');
    tx.objectStore('autosave').put(x, 'last');
    tx.onerror = function() { Shiny.setInputValue('autosave_fail', Date.now(), {priority: 'event'}); };
    tx.onabort = function() { Shiny.setInputValue('autosave_fail', Date.now(), {priority: 'event'}); };
  });
});
 
$(document).on('shiny:connected', function() {                    // on page load: is there an autosave?
  qcoderOpenDb(function(db) {
    var r = db.transaction('autosave').objectStore('autosave').get('last');
    r.onsuccess = function() {
      if (r.result) Shiny.setInputValue('autosave_found',
        {stamp: r.result.stamp, n_files: r.result.n_files, n_codes: r.result.n_codes}, {priority: 'event'});
    };
  });
});
 
Shiny.addCustomMessageHandler('autosave_get', function(x) {        // user chose Restore: hand the snapshot to R
  qcoderOpenDb(function(db) {
    var r = db.transaction('autosave').objectStore('autosave').get('last');
    r.onsuccess = function() { if (r.result) Shiny.setInputValue('autosave_data', {b64: r.result.data}, {priority: 'event'}); };
  });
});
 
// a short two-note chime when an AI job finishes (R sends 'qc_chime'); played by the browser, so no sound file is needed
var qcoderAudio = null;
Shiny.addCustomMessageHandler('qc_chime', function(x) {
  try {
    qcoderAudio = qcoderAudio || new (window.AudioContext || window.webkitAudioContext)();
    if (qcoderAudio.state === 'suspended') qcoderAudio.resume();
    [[660, 0], [880, 0.18]].forEach(function(n) {
      var o = qcoderAudio.createOscillator(), g = qcoderAudio.createGain(), t = qcoderAudio.currentTime + n[1];
      o.type = 'sine'; o.frequency.value = n[0];
      g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(0.25, t + 0.02);
      g.gain.exponentialRampToValueAtTime(0.0001, t + 0.5);
      o.connect(g); g.connect(qcoderAudio.destination); o.start(t); o.stop(t + 0.55);
    });
  } catch (err) {}
});

var qcoderDirty = false;                                           // changes since the last Save project
Shiny.addCustomMessageHandler('dirty', function(x) { qcoderDirty = !!x.on; });
window.addEventListener('beforeunload', function(e) {
  if (qcoderDirty) { e.preventDefault(); e.returnValue = ''; }
});


// ---- Edit themes popup: Enter saves (typed text is added first) ----
document.addEventListener('keydown', function(e) {
  var sel = document.getElementById('theme_pick');
  if (e.key !== 'Enter' || !sel || !e.target.closest || !sel.parentNode.contains(e.target) || e.target.tagName !== 'INPUT') return;
  if (e.target.value === '') {                 // nothing being typed: Enter = save what is shown
    e.preventDefault(); e.stopPropagation();
    document.getElementById('confirm_theme_edit').click();
  } else {                                     // typed text: let the box add it, then save
    setTimeout(function() { document.getElementById('confirm_theme_edit').click(); }, 200);
  }
}, true);

document.addEventListener('shown.bs.modal', function() {   // start typing straight away
  var s = document.getElementById('theme_pick');
  var t = s && s.parentNode.querySelector('.selectize-input input');
  if (t) t.focus();
});



// ---- Keep your place: when part of the page is redrawn, scrolling must NOT jump back to the top ----
// Many actions (renaming a code, accepting a quote, folding a theme, saving a comment ...) make R redraw a
// table or a list. While it is redrawn it is briefly empty, so the browser scrolls its box back to the top.
// Here we note how far every surrounding box was scrolled just before the redraw, and put it back after.
// The one exception is the document text: opening another document should start at the top.
var qcoderPlace = {};                                  // output id -> [{el: scrolling box, top: how far it was scrolled}]
var QCODER_PLACE_SKIP = {doc_view: true};

function qcoderNotePlace(el) {
  if (!el || !el.id || QCODER_PLACE_SKIP[el.id] || qcoderPlace[el.id]) return;
  var boxes = [];
  for (var p = el.parentElement; p; p = p.parentElement) {
    if (p.scrollTop > 0) boxes.push({el: p, top: p.scrollTop});
  }
  if (boxes.length) qcoderPlace[el.id] = boxes;
}
function qcoderRestorePlace(id) {
  var boxes = qcoderPlace[id];
  if (!boxes) return;
  var put = function() {
    boxes.forEach(function(b) { if (document.contains(b.el) && b.el.scrollTop !== b.top) b.el.scrollTop = b.top; });
  };
  put(); requestAnimationFrame(put);                   // now, and again once the new content has its full height
  [60, 200, 500].forEach(function(ms) { setTimeout(put, ms); });
  setTimeout(function() { delete qcoderPlace[id]; }, 700);
}
$(document).on('shiny:recalculating shiny:value', function(e) { qcoderNotePlace(e.target); });
$(document).on('shiny:recalculated', function(e) { if (e.target && e.target.id) qcoderRestorePlace(e.target.id); });
$(document).on('init.dt draw.dt', function(e) {        // tables finish drawing a moment later than other parts
  var out = e.target.closest && e.target.closest('.shiny-bound-output');
  if (out && out.id) qcoderRestorePlace(out.id);
});

// ---- Light / dark mode: remember the choice in this browser, and repaint the highlights when it changes ----
(function() {
  var saved = null;
  try { saved = localStorage.getItem('qcoder-mode'); } catch (e) {}
  if (saved === 'light' || saved === 'dark') document.documentElement.setAttribute('data-bs-theme', saved);
  $(function() {
    var sw = document.querySelector('bslib-input-dark-mode');
    if (sw && (saved === 'light' || saved === 'dark')) sw.setAttribute('mode', saved);
    new MutationObserver(function() {
      var m = document.documentElement.getAttribute('data-bs-theme');
      try { if (m) localStorage.setItem('qcoder-mode', m); } catch (e) {}
      qcoderPaint();
    }).observe(document.documentElement, {attributes: true, attributeFilter: ['data-bs-theme']});
  });
})();
