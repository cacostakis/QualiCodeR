# ---------------------------------------------------------------------------------------
# ADJUST WHERE A QUOTE STARTS AND ENDS (Codebook, button bar under the quote list).
#
# Tick ONE quote and click the arrows button. The quote opens in its surrounding text with a draggable bar
# on each side of the highlighted part. Drag a bar to any LETTER (in the same line or another), or click a bar
# and use the left / right arrow keys to move it one letter, then Save. A bar sits on the edge of the letter
# nearest the pointer, so dragging within a word works.
#
# Only the start, end and quote text change. Code, coder, status, comment and date stay as they are
# (adjusting a quote does not count as reviewing it). Spaces at the very start or end of the new quote
# are trimmed off when it is saved.
#
# NOT ALLOWED: a span that would overlap another quote of the same code in the same document (the same rule
# as when you code by hand). Nothing is changed and you are told which quote is in the way.
#
# The dragging itself is the small script inside span_adjust_body() below; R only builds the letters and
# saves the result.
# ---------------------------------------------------------------------------------------

# the text around a quote, one row per character: tibble(s, txt)  (s = position, 1-based)
span_chars <- function(text, start, end, reach = 600L) {
  n <- nchar(text)
  a <- max(1L, start - reach)
  b <- min(n, end + reach)
  tibble::tibble(s = a:b, txt = substring(text, a:b, a:b), a = a, b = b)
}

span_adjust_body <- function(row, text) {
  pc <- span_chars(text, row$char_start, row$char_end)
  n  <- nchar(text)
  si <- row$char_start - pc$a[1]                              # 0-based letter numbers
  ei <- row$char_end   - pc$a[1]
  letters_html <- paste0("<span class='qsp-p' data-s='", pc$s, "'>",
                         vapply(pc$txt, htmltools::htmlEscape, ""), "</span>", collapse = "")
  tagList(
    tags$style(HTML("
      #qsp-root { position: relative; white-space: pre-wrap; line-height: 2; user-select: none; touch-action: none; }
      #qsp-root .qsp-in { background: rgba(var(--qsp-rgb), var(--qsp-alpha)); }
      /* the bars float over the text (they are not part of it), so moving one never shifts the letters under the pointer.
         Each bar has a wide invisible grab area (24px), a thin visible line and a round knob (top = start, bottom = end). */
      #qsp-root .qsp-h { position: absolute; width: 24px; margin-left: -12px; cursor: ew-resize; touch-action: none; outline: none; }
      #qsp-root .qsp-h::before { content: ''; position: absolute; left: 9px; width: 6px; top: 0; bottom: 0; border-radius: 3px;
                                 background: var(--qcoder-accent); opacity: 0.9; }
      #qsp-root .qsp-h::after { content: ''; position: absolute; left: 4px; width: 16px; height: 16px; border-radius: 50%;
                                background: var(--qcoder-accent); border: 2px solid var(--qcoder-accent-fg); box-sizing: border-box; }
      #qsp-hs::after { top: -9px; }
      #qsp-he::after { bottom: -9px; }
      #qsp-root .qsp-h:hover::before, #qsp-root .qsp-h:focus::before, #qsp-root.qsp-drag .qsp-h::before { opacity: 1; box-shadow: 0 0 0 2px var(--qcoder-accent-fg); }
      #qsp-root.qsp-drag, #qsp-root.qsp-drag * { cursor: ew-resize; }
      #qsp-root.qsp-drag .qsp-h { pointer-events: none; }
      #qsp-root { cursor: text; }
      #qsp-bar { display: flex; flex-wrap: wrap; align-items: center; gap: 1rem; margin-top: .75rem; }")),
    p(class = "text-muted small",
      "Click anywhere in the text and the nearest bar jumps there, or drag a bar to any letter. ",
      "Click a bar and use the left and right arrow keys to move it one letter (hold Ctrl to move a word). ",
      "Then Save."),
    HTML(paste0(
      "<div id='qsp-root' data-si='", si, "' data-ei='", ei, "' style='",
      if (identical(row$status, "accepted")) "--qsp-rgb: var(--qcoder-hl-rgb); --qsp-alpha: var(--qcoder-hl-alpha);"
      else "--qsp-rgb: var(--qcoder-ai-rgb); --qsp-alpha: var(--qcoder-ai-alpha);", "'>",
      if (pc$a[1] > 1) "… " else "",
      letters_html,
      if (pc$b[1] < n) " …" else "",
      "<span class='qsp-h' id='qsp-hs' tabindex='0' title='Start of the quote'></span>",
      "<span class='qsp-h' id='qsp-he' tabindex='0' title='End of the quote'></span>",
      "</div>")),
    div(id = "qsp-bar",
      tags$label(class = "form-check-label small", tags$input(type = "checkbox", id = "qsp-snap", class = "form-check-input me-1"),
                 "Snap to whole words"),
      tags$button(type = "button", id = "qsp-reset", class = "btn btn-sm btn-outline-secondary", "Reset"),
      span(id = "qsp-info", class = "small text-muted")),
    tags$script(HTML("
      (function () {
        var root = document.getElementById('qsp-root'); if (!root) return;
        var P  = Array.prototype.slice.call(root.querySelectorAll('.qsp-p'));
        var hs = document.getElementById('qsp-hs'), he = document.getElementById('qsp-he');
        var si = +root.dataset.si, ei = +root.dataset.ei;
        var si0 = si, ei0 = ei, N = P.length;
        var snap = document.getElementById('qsp-snap'), info = document.getElementById('qsp-info');
        function isW(k) { return k >= 0 && k < N && /\\S/.test(P[k].textContent); }
        // edges: the start bar sits on edge si (left of letter si), the end bar on edge ei + 1 (right of letter ei)
        function snapEdge(e, side) {
          if (!(e > 0 && e < N && isW(e - 1) && isW(e))) return e;     // only when the edge is inside a word
          if (side === 'start') { while (e > 0 && isW(e - 1)) e--; } else { while (e < N && isW(e)) e++; }
          return e;
        }
        function wordEdge(e, dir) {
          if (dir > 0) { while (e < N && !isW(e)) e++; while (e < N && isW(e)) e++; }
          else { while (e > 0 && !isW(e - 1)) e--; while (e > 0 && isW(e - 1)) e--; }
          return e;
        }

        // put a bar at the left edge of letter k (start bar) or the right edge (end bar); the text itself never moves
        function place(h, k, side) {
          var r = document.createRange(); r.selectNodeContents(P[k]);
          var rects = r.getClientRects(); if (!rects.length) return;
          var rect = side === 'start' ? rects[0] : rects[rects.length - 1], base = root.getBoundingClientRect();
          h.style.left   = (side === 'start' ? rect.left : rect.right) - base.left + 'px';
          h.style.top    = (rect.top - base.top) + 'px';
          h.style.height = rect.height + 'px';
        }
        function render() {
          P.forEach(function (el, k) { el.classList.toggle('qsp-in', k >= si && k <= ei); });
          place(hs, si, 'start'); place(he, ei, 'end');
          var d = (ei - si + 1) - (ei0 - si0 + 1);
          info.textContent = (ei - si + 1) + ' letters' + (si === si0 && ei === ei0 ? ' (unchanged)' :
            ' (' + (d === 0 ? 'same length' : (d > 0 ? '+' : '') + d) + ' compared with before)');
          Shiny.setInputValue('span_pos', {start: +P[si].dataset.s, end: +P[ei].dataset.s});
        }
        // move a bar to an edge; the start never passes the end, nor the end the start
        function move(side, e) {
          e = Math.max(0, Math.min(N, e));
          if (snap.checked) e = snapEdge(e, side);
          if (side === 'start') si = Math.min(e, ei); else ei = Math.max(e - 1, si);
          render();
        }
        document.getElementById('qsp-reset').addEventListener('click', function () { si = si0; ei = ei0; render(); });
        snap.addEventListener('change', function () { move('start', si); move('end', ei + 1); });
        // the letter under the pointer, and which edge of it is nearer (0 = left edge, 1 = right edge); null if none
        function target(x, y) {
          var node = null, off = 0;
          if (document.caretPositionFromPoint) { var c = document.caretPositionFromPoint(x, y); if (c) { node = c.offsetNode; off = c.offset; } }
          else if (document.caretRangeFromPoint) { var r = document.caretRangeFromPoint(x, y); if (r) { node = r.startContainer; off = r.startOffset; } }
          var el = node && (node.nodeType === 3 ? node.parentNode : node);
          var p = el && el.closest ? el.closest('.qsp-p') : null;
          if (!p) { el = document.elementFromPoint(x, y); p = el && el.closest ? el.closest('.qsp-p') : null; off = 0; }
          if (!p || !root.contains(p)) return null;
          return {k: P.indexOf(p), off: off > 0 ? 1 : 0};
        }

        // dragging: the root keeps the pointer for the whole drag (the bars are never moved around in the page)
        var side = null;
        // pressing on a bar drags that bar; pressing anywhere else in the text picks the nearer bar and moves it there
        root.addEventListener('pointerdown', function (e) {
          var bar = e.target.closest ? e.target.closest('.qsp-h') : null;
          if (bar) side = bar === hs ? 'start' : 'end';
          else {
            var t = target(e.clientX, e.clientY); if (!t) return;
            var edge = t.k + t.off;
            side = Math.abs(edge - si) <= Math.abs(edge - (ei + 1)) ? 'start' : 'end';
            if (edge <= si) side = 'start'; else if (edge >= ei + 1) side = 'end';
            move(side, edge);
          }
          root.classList.add('qsp-drag');
          try { root.setPointerCapture(e.pointerId); } catch (err) {}
          e.preventDefault();
        });
        [[hs, 'start'], [he, 'end']].forEach(function (a) {
          a[0].addEventListener('keydown', function (e) {
            if (e.key !== 'ArrowLeft' && e.key !== 'ArrowRight') return;
            var dir = e.key === 'ArrowLeft' ? -1 : 1, cur = a[1] === 'start' ? si : ei + 1;
            move(a[1], e.ctrlKey || e.metaKey || snap.checked ? wordEdge(cur, dir) : cur + dir);
            e.preventDefault(); a[0].focus();
          });
        });
        root.addEventListener('pointermove', function (e) {
          if (!side) return;
          var t = target(e.clientX, e.clientY); if (!t) return;
          move(side, t.k + t.off);       // the edge of the letter nearest the pointer
        });
        function stop(e) { side = null; root.classList.remove('qsp-drag'); try { root.releasePointerCapture(e.pointerId); } catch (err) {} }
        root.addEventListener('pointerup', stop); root.addEventListener('pointercancel', stop);
        window.addEventListener('resize', render);
        // the dialog is still sliding open when this script runs (the letters have no size yet), so place the bars again
        // whenever the text changes size, and keep trying for a couple of seconds until they are in place
        if (window.ResizeObserver) new ResizeObserver(render).observe(root);
        var tries = 0, timer = setInterval(function () {
          render(); tries++;
          if (hs.style.height || tries > 40) clearInterval(timer);
        }, 50);
        render();
      })();"))
  )
}


span_adjust_server <- function(input, output, session, store) {

  span_id <- reactiveVal(NA_integer_)                           # the quote that was ticked when the button was clicked

  observeEvent(input$q_span, {
    ids <- as.integer(input$quote_ids)
    if (length(ids) != 1) {
      showNotification("Check exactly one quote to adjust it.", type = "warning"); return()
    }
    row  <- store$codes[store$codes$segment_id == ids, ]
    text <- store$files$qcoder_text[match(row$qcoder_file_name, store$files$qcoder_file_name)]
    if (nrow(row) != 1 || length(text) != 1 || is.na(text)) return()
    span_id(ids)
    showModal(modalDialog(
      title = paste0(row$code, " | ", row$qcoder_file_name),
      span_adjust_body(row, text), size = "l", easyClose = FALSE,
      footer = tagList(modalButton("Cancel"), actionButton("span_save", "Save", class = "btn-primary"))
    ))
  })

  observeEvent(input$span_save, {
    id  <- span_id(); req(!is.na(id))
    row <- store$codes[store$codes$segment_id == id, ]
    pos <- input$span_pos
    text <- store$files$qcoder_text[match(row$qcoder_file_name, store$files$qcoder_file_name)]
    s <- as.integer(pos$start); e <- as.integer(pos$end)
    if (nrow(row) != 1 || length(s) != 1 || length(e) != 1 || is.na(s) || is.na(e) || s < 1L || e > nchar(text) || s > e) {
      showNotification("Could not read the new start and end. Nothing was changed.", type = "error"); return()
    }
    new_q <- substr(text, s, e)                                  # spaces at the very start or end are not part of the quote
    s <- s + (nchar(new_q) - nchar(stringr::str_remove(new_q, "^\\s+")))
    e <- e - (nchar(new_q) - nchar(stringr::str_remove(new_q, "\\s+$")))
    if (s > e) { showNotification("The quote would be empty. Nothing was changed.", type = "error"); return() }
    if (s == row$char_start && e == row$char_end) { removeModal(); showNotification("The quote was not changed.", duration = 3); return() }

    others <- store$codes[store$codes$segment_id != id & store$codes$qcoder_file_name == row$qcoder_file_name &
                            tolower(store$codes$code) == tolower(row$code), ]
    clash  <- others[others$char_start <= e & others$char_end >= s, ]
    if (nrow(clash) > 0) {
      show <- paste0("“", substr(clash$quote, 1, 50), if (any(nchar(clash$quote) > 50)) "…" else "", "”")
      showNotification(HTML(paste0(
        "Not changed. '", htmltools::htmlEscape(row$code), "' already covers part of that text in another quote: <br>",
        paste(htmltools::htmlEscape(show), collapse = "<br>"), "<br>Move the bar so the quotes do not overlap.")),
        type = "error", duration = 12)
      return()
    }
    i <- store$codes$segment_id == id
    store$codes$char_start[i] <- s
    store$codes$char_end[i]   <- e
    store$codes$quote[i]      <- substr(text, s, e)
    removeModal()
    showNotification("Quote adjusted.", duration = 3)
  })
}
