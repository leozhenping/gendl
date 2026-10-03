/*
 * Copyright (c) 2026 Genworks International
 *
 * This program is free software: you can redistribute it and/or modify
 * it under the terms of the GNU Affero General Public License as
 * published by the Free Software Foundation, either version 3 of the
 * License, or (at your option) any later version.  Distributed WITHOUT
 * ANY WARRANTY; see <https://www.gnu.org/licenses/agpl-3.0.html>.
 *
 * split.js -- dividers between panes that can be dragged.
 *
 * A divider is any element with a data-split attribute, standing
 * between two panes of one flex container:
 *
 *   <div class="sluice-split" data-split="tree"
 *        data-a="#tree" data-b="#inspector"
 *        data-key="sluice-split-tree"></div>
 *
 *   data-split   its NAME
 *   data-a       the pane on one side of it (a selector)
 *   data-b       the pane on the other; either may name several panes
 *                (a selector list), which then count as one: a column
 *                against everything beside it
 *   data-scope   the element that is told the sizes; the divider's
 *                parent when not given
 *   data-container   the flex container the panes are laid out in,
 *                    when that is not the divider's parent
 *   data-key     where the browser keeps the choice (localStorage);
 *                none, and nothing is kept
 *   data-min-a, data-min-b   the least each pane may be, in pixels
 *   data-split-axis   "x" or "y", for a divider whose container is
 *                     not a flex container (a grid's columns and rows)
 *
 * This script lays nothing out.  It tells the SCOPE how the room is
 * shared, and the stylesheet does the rest:
 *
 *   data-split-NAME="x" or "y"    an attribute: the panes have been
 *                                 sized, along that axis
 *   --split-NAME-a, --split-NAME-b    two numbers in the proportion
 *                                     of the two panes
 *
 *   [data-split-tree] > #tree      { flex: var(--split-tree-a) 1 0%; }
 *   [data-split-tree] > #inspector { flex: var(--split-tree-b) 1 0%; }
 *
 * Proportions, not pixels: the panes keep their shares when the window
 * changes.  The axis is read from the divider's container each time
 * (a row: x; a column: y; or data-split-axis), so a layout that
 * stacks at one width and sets side by side at another has one divider
 * for both, and a share kept for each.  The divider itself is told its axis (data-axis) for
 * its cursor and its grip.
 *
 * Drag with the pointer; the arrow keys move a focused divider;
 * a double click, or Home, gives the panes back their own sizes.
 * While a drag is on, the body has the class "splitting" and the
 * divider "dragged".
 */
(function () {
  'use strict';

  function find(selector) {
    try { return selector ? document.querySelector(selector) : null; } catch (e) { return null; }
  }

  function findAll(selector) {
    try { return selector ? [].slice.call(document.querySelectorAll(selector)) : []; } catch (e) { return []; }
  }

  function axisOf(split) {
    var fixed = split.getAttribute('data-split-axis');
    if (fixed === 'x' || fixed === 'y') return fixed;
    var container = find(split.getAttribute('data-container')) || split.parentElement;
    if (!container) return 'x';
    var direction = getComputedStyle(container).flexDirection || 'row';
    return direction.indexOf('column') === 0 ? 'y' : 'x';
  }

  function parts(split) {
    var name = split.getAttribute('data-split');
    return {
      name: name,
      a: findAll(split.getAttribute('data-a')),
      b: findAll(split.getAttribute('data-b')),
      scope: find(split.getAttribute('data-scope')) || split.parentElement,
      key: split.getAttribute('data-key'),
      minA: Number(split.getAttribute('data-min-a')) || 80,
      minB: Number(split.getAttribute('data-min-b')) || 80
    };
  }

  function kept(p, axis) {
    if (!p.key) return null;
    try {
      var share = Number(localStorage.getItem(p.key + ':' + axis));
      return share > 0 && share < 1 ? share : null;
    } catch (e) { return null; }
  }

  function keep(p, axis, share) {
    if (!p.key) return;
    try {
      if (share == null) localStorage.removeItem(p.key + ':' + axis);
      else localStorage.setItem(p.key + ':' + axis, String(share));
    } catch (e) {}
  }

  function apply(p, axis, share) {
    if (!p.scope || !p.name) return;
    p.scope.style.setProperty('--split-' + p.name + '-a', String(Math.round(share * 10000)));
    p.scope.style.setProperty('--split-' + p.name + '-b', String(Math.round((1 - share) * 10000)));
    p.scope.setAttribute('data-split-' + p.name, axis);
  }

  function clear(p) {
    if (!p.scope || !p.name) return;
    p.scope.style.removeProperty('--split-' + p.name + '-a');
    p.scope.style.removeProperty('--split-' + p.name + '-b');
    p.scope.removeAttribute('data-split-' + p.name);
  }

  // The room a side's panes take along the axis, from the first to the
  // last of them; a pane that is not shown takes none.
  function extent(panes, axis) {
    var from = Infinity, to = -Infinity;
    panes.forEach(function (pane) {
      var r = pane.getBoundingClientRect();
      if (!r.width && !r.height) return;
      from = Math.min(from, axis === 'x' ? r.left : r.top);
      to = Math.max(to, axis === 'x' ? r.right : r.bottom);
    });
    return to > from ? { from: from, to: to } : null;
  }

  // The two sides as they stand: where A begins and ends along the
  // axis, how much the two have between them, and which comes first.
  function measure(p, axis) {
    var a = extent(p.a, axis), b = extent(p.b, axis);
    if (!a || !b) return null;
    var sizeA = a.to - a.from, sizeB = b.to - b.from;
    if (sizeA + sizeB <= 0) return null;
    return { a: a, sizeA: sizeA, total: sizeA + sizeB, aFirst: a.from <= b.from };
  }

  function clamp(p, size, total) {
    var least = Math.min(p.minA, total / 2), most = total - Math.min(p.minB, total / 2);
    return Math.max(least, Math.min(most, size));
  }

  // What the browser kept for this divider along the axis it has now;
  // nothing kept, or a divider that is not shown, and the panes are
  // the stylesheet's.
  function refresh(split) {
    var p = parts(split), axis = axisOf(split);
    split.setAttribute('data-axis', axis);
    var share = split.offsetParent === null ? null : kept(p, axis);
    if (share == null) clear(p); else apply(p, axis, share);
  }

  function bind(split) {
    if (split.splitBound) { refresh(split); return; }
    split.splitBound = true;
    if (!split.hasAttribute('tabindex')) split.setAttribute('tabindex', '0');
    if (!split.hasAttribute('role')) split.setAttribute('role', 'separator');

    var drag = null;

    function place(position) {
      var size = drag.m.aFirst ? position - drag.m.a.from - drag.grab : drag.m.a.to - position - drag.grab;
      drag.share = clamp(drag.p, size, drag.m.total) / drag.m.total;
      apply(drag.p, drag.axis, drag.share);
    }

    split.addEventListener('pointerdown', function (event) {
      if (event.button) return;
      var p = parts(split), axis = axisOf(split), m = measure(p, axis);
      if (!m) return;
      var position = axis === 'x' ? event.clientX : event.clientY;
      // where on the seam the pointer took hold, so that the seam does
      // not jump to the pointer
      var edge = m.aFirst ? m.a.to : m.a.from;
      drag = { p: p, axis: axis, m: m, share: null, grab: m.aFirst ? position - edge : edge - position };
      split.setAttribute('data-axis', axis);
      try { split.setPointerCapture(event.pointerId); } catch (e) {}
      split.classList.add('dragged');
      document.body.classList.add('splitting');
      event.preventDefault();
    });

    split.addEventListener('pointermove', function (event) {
      if (drag) place(drag.axis === 'x' ? event.clientX : event.clientY);
    });

    function done(event) {
      if (!drag) return;
      if (drag.share != null) keep(drag.p, drag.axis, drag.share);
      drag = null;
      try { split.releasePointerCapture(event.pointerId); } catch (e) {}
      split.classList.remove('dragged');
      document.body.classList.remove('splitting');
    }
    split.addEventListener('pointerup', done);
    split.addEventListener('pointercancel', done);

    function reset() {
      var p = parts(split), axis = axisOf(split);
      keep(p, axis, null);
      clear(p);
    }
    split.addEventListener('dblclick', reset);

    split.addEventListener('keydown', function (event) {
      var axis = axisOf(split), step = 0;
      if (event.key === 'Home') { reset(); event.preventDefault(); return; }
      if (axis === 'x' && event.key === 'ArrowLeft') step = -16;
      if (axis === 'x' && event.key === 'ArrowRight') step = 16;
      if (axis === 'y' && event.key === 'ArrowUp') step = -16;
      if (axis === 'y' && event.key === 'ArrowDown') step = 16;
      if (!step) return;
      var p = parts(split), m = measure(p, axis);
      if (!m) return;
      var share = clamp(p, m.sizeA + (m.aFirst ? step : -step), m.total) / m.total;
      apply(p, axis, share);
      keep(p, axis, share);
      event.preventDefault();
    });

    refresh(split);
  }

  function all() {
    var splits = document.querySelectorAll('[data-split]');
    for (var i = 0; i < splits.length; i++) bind(splits[i]);
  }

  var waiting = null;
  window.addEventListener('resize', function () {
    clearTimeout(waiting);
    waiting = setTimeout(all, 150);
  });

  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', all);
  else all();

  // for a page that adds a divider later, or changes its layout itself
  window.gdlSplit = { refresh: all };
})();
