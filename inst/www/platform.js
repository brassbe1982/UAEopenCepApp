// Light or dark mode. The choice stays in this browser. Before a choice, the
// platform opens in light mode, which is also how reports look.
(function() {
  function current() { return document.documentElement.getAttribute('data-bs-theme') === 'dark' ? 'dark' : 'light'; }
  function saved() { try { return localStorage.getItem('cepa-mode'); } catch (e) { return null; } }
  function label() {
    var other = current() === 'dark' ? 'Light' : 'Dark';
    document.querySelectorAll('.mode-switch').forEach(function(b) {
      var text = b.querySelector('.link-text');
      if (text.textContent !== other) text.textContent = other;
      b.setAttribute('aria-label', 'Switch to ' + other.toLowerCase() + ' mode');
      b.querySelector('.fa-moon').style.display = other === 'Dark' ? '' : 'none';
      b.querySelector('.fa-sun').style.display = other === 'Light' ? '' : 'none';
    });
  }
  function set(mode) { document.documentElement.setAttribute('data-bs-theme', mode); label(); }
  set(saved() === 'dark' ? 'dark' : 'light');
  document.addEventListener('click', function(e) {
    if (!e.target.closest('.mode-switch')) return;
    var mode = current() === 'dark' ? 'light' : 'dark';
    try { localStorage.setItem('cepa-mode', mode); } catch (e) {}
    set(mode);
  });
  // The page is drawn after sign-in, so its switch arrives later
  $(document).on('shiny:value', function() { setTimeout(label, 0); });
  $(label);
})();
