(function () {
  const form = document.getElementById('page-form');
  const table = document.getElementById('email-table');
  const toggle = document.getElementById('filter-toggle');
  const checklists = new Map();

  function selectionFields(parameter) {
    const names = [parameter, parameter + '-exclude', parameter + '-none'];
    return Array.from(form.querySelectorAll('input[type="hidden"]')).filter(input => names.includes(input.name));
  }

  function writeSelection(parameter, suffix, values) {
    selectionFields(parameter).forEach(input => input.remove());
    for (const value of values) {
      const input = document.createElement('input');
      input.type = 'hidden';
      input.name = parameter + suffix;
      input.value = value;
      form.appendChild(input);
    }
  }

  function saveChecklist(state) {
    const {parameter, boxes, reset} = state;
    const entries = [...boxes.values()];
    if (!reset && entries.every(box => box.checked === box.defaultChecked)) return;

    // "Deselect all, then check the wanted values" on a checklist that does not hold every value always
    // means "only these": an exclude list - the shorter form, or the mode of an applied filter - would
    // also show every value that was never loaded.
    if (state.truncated && state.clearedAll) {
      const picked = entries.filter(box => box.checked).map(box => box.value);
      if (picked.length === 0) writeSelection(parameter, '-none', ['true']);
      else writeSelection(parameter, '', picked);
      return;
    }

    const fields = reset ? [] : selectionFields(parameter);
    const none = fields.some(input => input.name === parameter + '-none');
    const included = fields.filter(input => input.name === parameter);
    const excluded = fields.filter(input => input.name === parameter + '-exclude');

    if (none || included.length || excluded.length) {
      // Keep the applied mode and change only values the user touched. A capped or scoped
      // checklist may omit other applied values, and their absence is not a change.
      const includeMode = none || included.length > 0;
      const values = new Set((none ? [] : includeMode ? included : excluded).map(input => input.value));
      for (const box of entries) {
        if (box.checked === box.defaultChecked) continue;
        if (box.checked === includeMode) values.add(box.value);
        else values.delete(box.value);
      }
      if (includeMode && values.size === 0) writeSelection(parameter, '-none', ['true']);
      else writeSelection(parameter, includeMode ? '' : '-exclude', values);
      return;
    }

    // A fresh selection can use the shorter representation. Reset starts from an unfiltered column.
    const checked = entries.filter(box => box.checked).map(box => box.value);
    const unchecked = entries.filter(box => !box.checked).map(box => box.value);
    if (unchecked.length === 0) writeSelection(parameter, '', []);
    // A truncated checklist does not hold every value: only the unchecked values are excluded, as an
    // include list would also hide every value that was never loaded ("deselect all" is handled above).
    else if (state.truncated) writeSelection(parameter, '-exclude', unchecked);
    else if (checked.length === 0) writeSelection(parameter, '-none', ['true']);
    else if (checked.length <= unchecked.length) writeSelection(parameter, '', checked);
    else writeSelection(parameter, '-exclude', unchecked);
  }

  async function fetchOptions(state, query) {
    const params = new URLSearchParams(window.location.search);
    params.set('column', state.column);
    if (query) params.set('q', query);
    const response = await fetch('/emails/filter-options?' + params, {headers: {'Accept': 'application/json'}});
    if (!response.ok) throw new Error('Could not load filter options');
    return response.json();
  }

  function addOptions(state, options) {
    const fragment = document.createDocumentFragment();
    for (const option of options) {
      if (state.boxes.has(option.value)) continue;
      const label = document.createElement('label');
      label.className = 'flex items-center gap-2 min-w-0';
      label.title = option.label;
      const box = document.createElement('input');
      box.type = 'checkbox';
      box.className = 'checkbox checkbox-sm shrink-0';
      box.value = option.value;
      box.defaultChecked = option.checked;
      // After "deselect all", values found later by the search start unchecked as well.
      box.checked = !state.clearedAll && (state.reset || box.defaultChecked);
      label.appendChild(box);

      if (option.color) {
        const swatch = document.createElement('span');
        swatch.className = 'inline-block size-2.5 rounded-full shrink-0';
        swatch.style.backgroundColor = option.color;
        label.appendChild(swatch);
      }

      const text = document.createElement('span');
      text.className = 'truncate';
      text.textContent = option.label;
      label.appendChild(text);
      state.boxes.set(option.value, box);
      fragment.appendChild(label);
    }
    state.options.appendChild(fragment);
  }

  function visibleBoxes(state) {
    return [...state.boxes.values()].filter(box => !box.parentElement.hidden);
  }

  function updateMaster(state) {
    const visible = visibleBoxes(state);
    const checked = visible.filter(box => box.checked).length;
    state.master.disabled = visible.length === 0;
    state.master.checked = checked > 0 && checked === visible.length;
    state.master.indeterminate = checked > 0 && checked < visible.length;
  }

  function filterVisibleOptions(state) {
    const query = (state.search?.value || '').trim().toLowerCase();
    for (const box of state.boxes.values()) {
      const label = box.parentElement;
      label.hidden = !label.title.toLowerCase().includes(query);
    }
    updateMaster(state);
    state.status.textContent = visibleBoxes(state).length ? (state.truncated ? state.status.dataset.truncated : '') : state.status.dataset.empty;
  }

  async function loadChecklist(state) {
    if (state.loading || state.loaded) return;
    state.loading = true;
    state.retry.hidden = true;
    state.status.textContent = state.status.dataset.loading;
    try {
      const result = await fetchOptions(state);
      addOptions(state, result.options);
      state.truncated = result.truncated;
      state.loaded = true;
      if (state.search) state.search.disabled = false;
      state.apply.disabled = false;
      state.resetButton.disabled = false;
      filterVisibleOptions(state);
    } catch (_) {
      state.status.textContent = state.status.dataset.error;
      state.retry.hidden = false;
    } finally {
      state.loading = false;
    }
  }

  function searchChecklist(state) {
    clearTimeout(state.searchTimer);
    const revision = ++state.searchRevision;
    const query = state.search.value.trim();
    filterVisibleOptions(state);
    if (!state.truncated || query.length < 2) return;

    state.status.textContent = state.status.dataset.loading;
    state.searchTimer = setTimeout(async () => {
      try {
        const options = await fetchOptions(state, query);
        if (revision !== state.searchRevision) return;
        addOptions(state, options);
        filterVisibleOptions(state);
      } catch (_) {
        if (revision === state.searchRevision) state.status.textContent = state.status.dataset.error;
      }
    }, 250);
  }

  for (const panel of table.querySelectorAll('[data-column]')) {
    const dropdown = panel.closest('details');
    const state = {
      column: panel.dataset.column,
      parameter: panel.dataset.parameter,
      dropdown,
      boxes: new Map(),
      options: panel.querySelector('[data-checklist-options]'),
      search: panel.querySelector('[data-checklist-search]'),
      master: panel.querySelector('[data-checklist-master]'),
      status: panel.querySelector('[data-checklist-status]'),
      retry: panel.querySelector('[data-checklist-retry]'),
      apply: panel.querySelector('[data-checklist-apply]'),
      resetButton: panel.querySelector('[data-checklist-reset]'),
      reset: false,
      clearedAll: false,
      searchRevision: 0
    };
    checklists.set(state.parameter, state);
    dropdown.addEventListener('toggle', () => {
      if (dropdown.open) loadChecklist(state);
    });
    state.retry.addEventListener('click', () => loadChecklist(state));
    state.search?.addEventListener('input', () => searchChecklist(state));
    state.options.addEventListener('change', () => updateMaster(state));
    state.master.addEventListener('change', () => {
      const visible = visibleBoxes(state);
      for (const box of visible) box.checked = state.master.checked;
      if (visible.length === state.boxes.size) state.clearedAll = !state.master.checked;
      updateMaster(state);
    });
    state.resetButton.addEventListener('click', () => {
      state.reset = true;
      state.clearedAll = false;
      for (const box of state.boxes.values()) box.checked = true;
      updateMaster(state);
    });
    panel.querySelector('[data-checklist-cancel]').addEventListener('click', () => {
      state.reset = false;
      state.clearedAll = false;
      for (const box of state.boxes.values()) box.checked = box.defaultChecked;
      updateMaster(state);
      dropdown.open = false;
    });
  }

  form.addEventListener('submit', () => {
    for (const state of checklists.values()) saveChecklist(state);
  });

  // Back to this page from the back/forward cache restores it as it was left: with the hidden filter
  // fields a view button or the checklists rewrote just before leaving, while the chips still show the
  // old filters - the next search would apply the hidden ones. Load the page afresh instead.
  window.addEventListener('pageshow', event => {
    if (event.persisted) window.location.reload();
  });

  function showFilters(on) {
    const value = on ? 'on' : 'off';
    table.dataset.filters = value;
    toggle.setAttribute('aria-pressed', String(on));
    toggle.classList.toggle('btn-active', on);
    for (const input of document.querySelectorAll('form[action="/emails"] input[name="filters"]')) {
      input.value = on ? 'on' : '';
    }
  }

  showFilters(table.dataset.filters === 'on');
  toggle.addEventListener('click', () => {
    const on = table.dataset.filters !== 'on';
    if (!on) for (const state of checklists.values()) state.dropdown.open = false;
    const url = new URL(window.location.href);
    if (on) url.searchParams.set('filters', 'on');
    else url.searchParams.delete('filters');
    window.history.replaceState(null, '', url);
    showFilters(on);
  });

  document.addEventListener('click', event => {
    for (const state of checklists.values()) {
      if (state.dropdown.open && !state.dropdown.contains(event.target)) state.dropdown.open = false;
    }
  });

  for (const button of form.querySelectorAll('[data-clear-filter]')) {
    button.addEventListener('click', () => {
      const filter = button.dataset.clearFilter;
      const state = checklists.get(filter);
      if (state) {
        writeSelection(filter, '', []);
        state.reset = false;
        for (const box of state.boxes.values()) box.checked = box.defaultChecked;
      } else if (filter === 'metadata') {
        form.elements.filter.value = 'all';
      } else if (filter === 'date') {
        form.elements['date-from'].value = '';
        form.elements['date-to'].value = '';
      } else {
        const field = {suggestion: 'suggest-category', search: 'search-text', batch: 'batch'}[filter];
        form.elements[field].value = '';
      }
      form.requestSubmit();
    });
  }
})();
