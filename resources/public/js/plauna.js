// Shared by every page of base.html. Loaded in <head> without defer, so the helpers exist before any
// page script runs.
(function () {
  // A request of a page script whose session expired gets 401 instead of the login page (which
  // fetch would silently follow): open the login page instead of showing it as an error.
  var originalFetch = window.fetch;
  window.fetch = function (input, init) {
    // Marks the request as a page script's, also over plain HTTP, where browsers send no
    // Sec-Fetch-Mode header.
    var options = Object.assign({}, init || {});
    var headers = new Headers(options.headers || {});
    headers.set('X-Plauna-Fetch', '1');
    options.headers = headers;
    return originalFetch.call(this, input, options).then(function (response) {
      if (response.status === 401) { window.location.href = '/login'; }
      return response;
    });
  };

  // .then(plaunaThen(next)): run next only for a successful response, otherwise show the server's
  // message - a failed save must not look like a successful one.
  window.plaunaThen = function (next) {
    return function (response) {
      if (response.ok) { return next(response); }
      if (response.status === 401) { return; }
      return response.text().then(function (text) {
        alert((text || 'The request failed.') + ' (HTTP ' + response.status + ')');
      });
    };
  };

  // The language switch returns to the page it was used on. A page rendered as the answer to a
  // form post (the Database page) names its own address; its URL is the POST route.
  window.plaunaSwitchLanguage = function (select) {
    var own = document.querySelector('meta[name="plauna-refresh-url"]');
    select.form.elements['redirect-url'].value = own ? own.content : window.location.pathname + window.location.search;
    select.form.submit();
  };

  // The texts a page keeps in the data-* attributes of element, in the page's language:
  // text('assigning', 3, 10) is data-assigning with {0} and {1} replaced by 3 and 10.
  window.plaunaTexts = function (element) {
    var data = element.dataset;
    return function (key) {
      var value = data[key] || '';
      for (var i = 1; i < arguments.length; i++) { value = value.split('{' + (i - 1) + '}').join(arguments[i]); }
      return value;
    };
  };

  // Give an e-mail a category, which also moves it on the mail server. Resolves to the response
  // status: 204 done, 200 the category is kept but the move failed, 404 the mail server does not have
  // the e-mail (force sets the category anyway), 0 the request did not get through.
  window.plaunaPostCategory = function (messageId, category, force) {
    var fields = {'message-id': messageId, 'category': category};
    if (force) { fields.force = 'true'; }
    return fetch('/metadata/category', {
      method: 'POST',
      headers: {'Content-Type': 'application/x-www-form-urlencoded'},
      body: new URLSearchParams(fields)
    }).then(function (res) { return res.status; }, function () { return 0; });
  };

  // Give several e-mails a category, one after the other (each one is a move on the mail server).
  // run.items are elements with data-message-id; run.status shows the progress. E-mails the mail
  // server does not have are asked about once at the end instead of one dialog each. run.assigned(item)
  // and run.failed(item, status) are called as each e-mail is done. Resolves to the counts
  // {assigned, failed, missing}.
  window.plaunaAssignInTurn = async function (run) {
    var counts = {assigned: 0, failed: 0, missing: 0};
    var missing = [];
    function settle(item, status) {
      if (status === 204) {
        counts.assigned++;
        if (run.assigned) { run.assigned(item); }
      } else {
        counts.failed++;
        if (run.failed) { run.failed(item, status); }
      }
    }
    for (var i = 0; i < run.items.length; i++) {
      run.status.textContent = run.text('assigning', i + 1, run.items.length);
      var status = await plaunaPostCategory(run.items[i].dataset.messageId, run.category, false);
      if (status === 404) { missing.push(run.items[i]); } else { settle(run.items[i], status); }
    }
    run.status.textContent = '';
    if (missing.length > 0) {
      if (window.confirm(run.text('missingConfirm', missing.length, run.categoryName))) {
        for (var j = 0; j < missing.length; j++) {
          settle(missing[j], await plaunaPostCategory(missing[j].dataset.messageId, run.category, true));
        }
      } else {
        counts.missing = missing.length;
      }
    }
    return counts;
  };

  // The summary of a plaunaAssignInTurn run: first, then the e-mails left out and the failed ones.
  window.plaunaAssignSummary = function (text, first, counts) {
    var parts = [first];
    if (counts.missing) { parts.push(text('missing', counts.missing)); }
    if (counts.failed) { parts.push(text('failed', counts.failed)); }
    return parts.join(' ');
  };

  // Toasts that are not errors go away by themselves.
  document.addEventListener('DOMContentLoaded', function () {
    document.querySelectorAll('.toast [data-sticky="false"]').forEach(function (toast) {
      setTimeout(function () { toast.remove(); }, 8000);
    });
  });

  // The phone's "More" menu closes when tapping elsewhere.
  document.addEventListener('click', function (event) {
    var more = document.getElementById('more-menu');
    if (more && more.open && !more.contains(event.target)) { more.open = false; }
  });
})();
