// Assigning suggested e-mails to a category on its page (category.html), through the same requests as
// the bulk bar of the e-mail list (plaunaAssignInTurn in plauna.js). Assigned e-mails leave their
// group; an empty group leaves the page.
(function () {
  var texts = document.getElementById('category-texts');
  if (!texts) { return; }
  var text = plaunaTexts(texts);
  var running = false;

  function setBusy(busy) {
    running = busy;
    document.querySelectorAll('.assign-group, .assign-picked').forEach(function (button) { button.disabled = busy; });
  }

  function refreshGroup(group) {
    var left = group.querySelectorAll('.suggestion-email').length;
    if (left === 0) {
      group.remove();
      return;
    }
    var button = group.querySelector('.assign-group');
    button.textContent = button.dataset.label.split('{0}').join(left);
    var count = group.querySelector('.group-count');
    count.textContent = count.dataset.label.split('{0}').join(left);
  }

  async function assign(group, rows) {
    if (running || rows.length === 0) { return; }
    setBusy(true);
    var status = group.querySelector('.group-status');
    var counts = await plaunaAssignInTurn({
      items: rows, category: texts.dataset.category, categoryName: texts.dataset.categoryName, text: text, status: status,
      assigned: function (row) { row.remove(); }
    });
    status.textContent = plaunaAssignSummary(text, text('done', counts.assigned), counts);
    setBusy(false);
    refreshGroup(group);
  }

  document.querySelectorAll('.suggestion-group').forEach(function (group) {
    group.querySelector('.assign-group').addEventListener('click', function () {
      assign(group, Array.prototype.slice.call(group.querySelectorAll('.suggestion-email')));
    });
    group.querySelector('.assign-picked').addEventListener('click', function () {
      assign(group, Array.prototype.filter.call(group.querySelectorAll('.suggestion-email'), function (row) {
        return row.querySelector('.suggestion-pick').checked;
      }));
    });
  });
})();
