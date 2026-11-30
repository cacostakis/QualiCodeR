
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
  var cs = getComputedStyle(document.documentElement);
  var rgb = cs.getPropertyValue('--qcoder-hl-rgb').trim() || QCODER_RGB;
  var alpha = cs.getPropertyValue('--qcoder-hl-alpha').trim() || QCODER_ALPHA;
  var n = idx.length - 1, css = '';
  qcoderSegs.forEach(function(s) {
    var a = Math.max(0, s.start - 1), b = Math.min(n, s.end);
    if (b <= a) return;
    var r = new Range(); r.setStart(node, idx[a]); r.setEnd(node, idx[b]);
    var name = 'qcoder-c' + s.id;
    CSS.highlights.set(name, new Highlight(r));
    qcoderNames.push(name);
    var col = (s.status && s.status !== 'accepted') ? QCODER_AI_RGB : rgb;   // unreviewed quotes: orange
    css += '::highlight(' + name + '){background-color:rgba(' + col + ',' + alpha + ');}';
  });
  qcoderQs.forEach(function(q, i) {         // marked interview questions: violet and underlined
    var a = Math.max(0, q.start - 1), b = Math.min(n, q.end);
    if (b <= a) return;
    var r = new Range(); r.setStart(node, idx[a]); r.setEnd(node, idx[b]);
    var name = 'qcoder-q' + i;
    CSS.highlights.set(name, new Highlight(r));
    qcoderNames.push(name);
    css += q.none                               // text marked "Not under any question": grey, dotted underline
      ? '::highlight(' + name + '){background-color:rgba(160,160,160,0.28);text-decoration:underline dotted;}'
      : '::highlight(' + name + '){background-color:rgba(' + QCODER_Q_RGB + ',0.35);text-decoration:underline;}';
  });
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


// ---- Save project: browse window (Chrome/Edge); falls back to a normal download elsewhere ----
var qcoderSaveHandle = null;

$(document).on('click', '#save_project', async function(e) {
  if (e.shiftKey) qcoderSaveHandle = null;          // Shift+click = pick a new file
  if (window.showSaveFilePicker && !qcoderSaveHandle) {
    var d = new Date();
var p2 = function(n) { return String(n).padStart(2, '0'); };
    var stamp = d.getFullYear() + '-' + p2(d.getMonth() + 1) + '-' + p2(d.getDate()) + '_' + p2(d.getHours()) + p2(d.getMinutes());    try {
      qcoderSaveHandle = await window.showSaveFilePicker({
        suggestedName: 'qcoder_project_' + stamp + '.rds',
        types: [{description: 'qcoder project', accept: {'application/octet-stream': ['.rds']}}]
      });
    } catch (err) {
          if (err && err.name === 'AbortError') return;      // you closed the window: do nothing
          console.warn('Save window unavailable, using a normal download:', err);
          qcoderSaveHandle = null;                           // anything else: fall back to a download
        }  }
  Shiny.setInputValue('save_request', Date.now(), {priority: 'event'});
});

Shiny.addCustomMessageHandler('save_data', async function(x) {
  var bin = atob(x.b64), bytes = new Uint8Array(bin.length);
  for (var i = 0; i < bin.length; i++) bytes[i] = bin.charCodeAt(i);
  if (qcoderSaveHandle) {
    try {
      var w = await qcoderSaveHandle.createWritable();
      await w.write(bytes);
      await w.close();
      Shiny.setInputValue('save_done', qcoderSaveHandle.name, {priority: 'event'});
      return;
    } catch (err) { qcoderSaveHandle = null; }       // permission lost: fall back to download
  }
  var a = document.createElement('a');
  a.href = URL.createObjectURL(new Blob([bytes]));
  a.download = x.name;
  document.body.appendChild(a); a.click(); a.remove();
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


