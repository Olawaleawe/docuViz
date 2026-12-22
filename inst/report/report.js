document.querySelectorAll('.table').forEach(function (box) {
  var body = box.querySelector('tbody');
  var heads = Array.from(box.querySelectorAll('th'));
  heads.forEach(function (th, j) {
    th.querySelector('button').addEventListener('click', function () {
      var up = th.getAttribute('aria-sort') !== 'ascending';
      heads.forEach(function (h) { h.removeAttribute('aria-sort'); });
      th.setAttribute('aria-sort', up ? 'ascending' : 'descending');
      var key = function (tr) {
        var td = tr.children[j];
        if (!td.hasAttribute('data-v')) return td.textContent;
        return td.dataset.v === '' ? null : Number(td.dataset.v);
      };
      Array.from(body.rows).sort(function (a, b) {
        var x = key(a), y = key(b);
        if (x === null || y === null) return (x === null) - (y === null);
        var c = typeof x === 'number' ? x - y : x.localeCompare(y);
        return up ? c : -c;
      }).forEach(function (tr) { body.appendChild(tr); });
    });
  });
  var input = box.querySelector('input');
  if (input) input.addEventListener('input', function () {
    var q = input.value.toLowerCase();
    Array.from(body.rows).forEach(function (tr) {
      tr.hidden = tr.textContent.toLowerCase().indexOf(q) < 0;
    });
  });
});
