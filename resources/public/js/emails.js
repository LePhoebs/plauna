// The e-mail list (emails.html): each row's category dropdown, the bulk bar for ticked e-mails, the
// views above the list and the date range. The column filters are in email-filters.js.
(function () {
  var GREEN = '#16a34a', AMBER = '#d97706', RED = '#dc2626';
  var text = plaunaTexts(document.getElementById('list-texts'));
  var table = document.getElementById('email-table');

  // Briefly outline a field to show the outcome of an auto-save.
  function flash(el, color) {
    el.style.outline = '2px solid ' + color;
    setTimeout(function () { el.style.outline = ''; }, 1400);
  }

  // A category dropdown shows its category's color as a left border, which works however the browser
  // renders a closed <select>.
  function applyCategoryColor(select) {
    var option = select.options[select.selectedIndex];
    select.style.borderLeftColor = (option && option.dataset.color) || 'transparent';
  }

  function setSavedCategory(select, category) {
    select.value = category;
    select.dataset.savedValue = category;
    applyCategoryColor(select);
  }

  function restoreSavedCategory(select) { setSavedCategory(select, select.dataset.savedValue); }

  document.querySelectorAll('.category-select').forEach(function (select) { setSavedCategory(select, select.value); });

  // ── One e-mail's dropdown ─────────────────────────────────────────────────────────────────────
  // A change saves (and moves) at once. When the mail server does not have the e-mail, a small dialog
  // next to the dropdown asks whether to change the category anyway.

  var dialog = document.getElementById('missing-email-category-dialog');
  var pendingSelect = null;

  function showMissingDialog(select) {
    if (pendingSelect && pendingSelect !== select) {
      pendingSelect.disabled = false;
      restoreSavedCategory(pendingSelect);
    }
    var rect = select.getBoundingClientRect();
    var dialogWidth = Math.min(288, window.innerWidth - 16);
    dialog.classList.remove('hidden');
    var below = rect.bottom + 6;
    var above = rect.top - dialog.offsetHeight - 6;
    var top = below + dialog.offsetHeight <= window.innerHeight - 8 ? below : above;
    dialog.style.left = Math.max(8, Math.min(rect.left, window.innerWidth - dialogWidth - 8)) + 'px';
    dialog.style.top = Math.max(8, Math.min(top, window.innerHeight - dialog.offsetHeight - 8)) + 'px';
    pendingSelect = select;
    dialog.querySelector('button').focus();
  }

  function saveCategoryChange(select, force) {
    select.disabled = true;
    plaunaPostCategory(select.dataset.messageId, select.value, force).then(function (status) {
      // The dropdown stays disabled while the dialog is open, so another change cannot replace the
      // value the dialog asks about.
      if (status === 404 && !force) { showMissingDialog(select); return; }
      select.disabled = false;
      if (status === 204) {
        setSavedCategory(select, select.value);
        flash(select, GREEN);
      } else {
        restoreSavedCategory(select);
        flash(select, status === 200 ? AMBER : RED);
      }
    });
  }

  function answerMissingDialog(changeAnyway) {
    var select = pendingSelect;
    dialog.classList.add('hidden');
    pendingSelect = null;
    if (!select) { return; }
    if (changeAnyway) {
      saveCategoryChange(select, true);
    } else {
      select.disabled = false;
      restoreSavedCategory(select);
    }
  }

  dialog.querySelectorAll('[data-missing-answer]').forEach(function (button) {
    button.addEventListener('click', function () { answerMissingDialog(button.dataset.missingAnswer === 'yes'); });
  });
  document.addEventListener('keydown', function (event) {
    if (event.key === 'Escape' && pendingSelect) { answerMissingDialog(false); }
  });
  table.addEventListener('change', function (event) {
    var select = event.target;
    if (!select.classList.contains('category-select')) { return; }
    applyCategoryColor(select);
    saveCategoryChange(select, false);
  });

  // ── Bulk bar ──────────────────────────────────────────────────────────────────────────────────
  // Gives the e-mails ticked in the first column a category, each through the same request as its
  // own dropdown. Its row shows the outcome.
  (function () {
    var bar = document.getElementById('bulk-category-bar');
    if (!bar) { return; }
    var selectAll = document.getElementById('email-select-all');
    var countLabel = document.getElementById('bulk-category-count');
    var categorySelect = document.getElementById('bulk-category-select');
    var applyButton = document.getElementById('bulk-category-apply');
    var clearButton = document.getElementById('bulk-category-clear');
    var statusLabel = document.getElementById('bulk-category-status');
    var running = false;
    var lastClicked = null;

    function boxes() { return Array.prototype.slice.call(document.querySelectorAll('.email-select-checkbox')); }
    function selectedBoxes() { return boxes().filter(function (box) { return box.checked; }); }
    function rowSelect(box) { return box.closest('tr').querySelector('.category-select'); }
    function rowBox(select) { return select.closest('tr').querySelector('.email-select-checkbox'); }

    function update() {
      var all = boxes();
      var count = selectedBoxes().length;
      selectAll.checked = all.length > 0 && count === all.length;
      selectAll.indeterminate = count > 0 && count < all.length;
      selectAll.disabled = running;
      all.forEach(function (box) { box.disabled = running; });
      countLabel.textContent = count === 1 ? text('selectedOne') : text('selectedMany', count);
      // The bar floats over the list only while something is ticked, a run is going or its result is shown.
      bar.hidden = count === 0 && !running && statusLabel.textContent === '';
      categorySelect.disabled = running || count === 0;
      applyButton.disabled = running || count === 0 || categorySelect.value === '__choose';
      // ✕ also closes the bar that only shows the result of the last run.
      clearButton.disabled = running || (count === 0 && statusLabel.textContent === '');
    }

    async function assign() {
      var category = categorySelect.value;
      if (category === '__choose') { return; }
      var categoryName = categorySelect.options[categorySelect.selectedIndex].text;
      var unchanged = 0;
      var selects = [];
      selectedBoxes().forEach(function (box) {
        var select = rowSelect(box);
        if (select.dataset.savedValue === category) {
          unchanged++;
          box.checked = false;
        } else {
          select.disabled = true;
          selects.push(select);
        }
      });
      running = true;
      update();
      var counts = await plaunaAssignInTurn({
        items: selects, category: category, categoryName: categoryName, text: text, status: statusLabel,
        assigned: function (select) {
          setSavedCategory(select, category);
          flash(select, GREEN);
          rowBox(select).checked = false;
        },
        // 200: the move failed and the category was kept; anything else is an error.
        failed: function (select, status) { flash(select, status === 200 ? AMBER : RED); }
      });
      selects.forEach(function (select) { select.disabled = false; });
      var first = text('assigned', counts.assigned, categoryName) + (unchanged ? ' ' + text('unchanged', unchanged) : '');
      statusLabel.textContent = plaunaAssignSummary(text, first, counts);
      running = false;
      update();
    }

    table.addEventListener('click', function (event) {
      var box = event.target;
      if (!box.classList || !box.classList.contains('email-select-checkbox')) { return; }
      // Shift-click ticks or unticks every e-mail between the previous click and this one.
      var all = boxes();
      if (event.shiftKey && lastClicked && lastClicked !== box) {
        var from = all.indexOf(lastClicked);
        var to = all.indexOf(box);
        if (from !== -1 && to !== -1) {
          all.slice(Math.min(from, to), Math.max(from, to) + 1).forEach(function (other) { other.checked = box.checked; });
        }
      }
      lastClicked = box;
      statusLabel.textContent = '';
      update();
    });
    function tickAll(checked) {
      boxes().forEach(function (box) { box.checked = checked; });
      statusLabel.textContent = '';
      update();
    }
    selectAll.addEventListener('change', function () { tickAll(selectAll.checked); });
    clearButton.addEventListener('click', function () { tickAll(false); });
    categorySelect.addEventListener('change', update);
    applyButton.addEventListener('click', assign);
    update();
  })();

  // ── Views and date range ──────────────────────────────────────────────────────────────────────

  // The views above the list ("All", "Uncategorized" ...) set the metadata filter and apply it.
  document.querySelectorAll('[data-view]').forEach(function (button) {
    button.addEventListener('click', function () {
      document.getElementById('metadata-filter-input').value = button.dataset.view;
      document.getElementById('page-form').requestSubmit();
    });
  });

  // A single flatpickr calendar drives the two hidden date-from/date-to fields that #page-form
  // actually submits.
  (function () {
    var fromInput = document.getElementById('date-from-input');
    var toInput = document.getElementById('date-to-input');
    var rangeInput = document.getElementById('date-range-input');
    var clearButton = document.getElementById('date-range-clear');
    if (typeof flatpickr === 'undefined') {
      // The picker script failed to load: fall back to the hidden bounds as plain native date
      // inputs so the filter stays usable (and an active range clearable) without it.
      rangeInput.style.display = 'none';
      clearButton.style.display = 'none';
      fromInput.type = 'date';
      toInput.type = 'date';
      fromInput.className = toInput.className = 'input';
      return;
    }
    // Range mode cannot represent a one-sided bound: a single defaultDate renders as the range
    // START and the next click extends from it, so a "to"-only filter would display - and then
    // submit - as a "from" date. Preselect only complete ranges; describe one-sided bounds as text.
    var completeRange = (fromInput.value && toInput.value) ? [fromInput.value, toInput.value] : [];
    var picker = flatpickr(rangeInput, {
      mode: 'range',
      dateFormat: 'Y-m-d',
      defaultDate: completeRange,
      onChange: function (selectedDates) {
        fromInput.value = selectedDates[0] ? flatpickr.formatDate(selectedDates[0], 'Y-m-d') : '';
        toInput.value = selectedDates[1] ? flatpickr.formatDate(selectedDates[1], 'Y-m-d') : '';
      }
    });
    if (fromInput.value && !toInput.value) { rangeInput.value = text('dateFrom', fromInput.value); }
    if (!fromInput.value && toInput.value) { rangeInput.value = text('dateUntil', toInput.value); }
    // clear() fires onChange with no dates, which already blanks both hidden fields.
    clearButton.addEventListener('click', function () { picker.clear(); });
  })();
})();
