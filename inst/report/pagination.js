// Mirror the native pager. The original table owns page, sort and filter state.
(() => {
  const report = document.getElementById('report');
  if (!report) return;

  function attach() {
    for (const table of report.querySelectorAll('.table-scroll')) {
      const toolbar = table.previousElementSibling;
      const bottom = table.nextElementSibling;
      if (!toolbar?.matches('.controls') || !bottom?.matches('.controls') ||
          toolbar.querySelector('.iotc-pager')) continue;
      const [back, range, forward] = bottom.children;
      if (!back?.matches('button') || !range?.matches('span') || !forward?.matches('button')) continue;

      const top = document.createElement('div');
      top.className = 'iotc-pager';
      top.setAttribute('role', 'group');
      top.setAttribute('aria-label', 'Table pagination');
      const previous = back.cloneNode(true);
      const count = document.createElement('span');
      const next = forward.cloneNode(true);
      previous.onclick = () => back.click();
      next.onclick = () => forward.click();
      top.append(previous, count, next);
      toolbar.append(top);

      function sync() {
        previous.disabled = back.disabled;
        next.disabled = forward.disabled;
        count.textContent = range.textContent;
      }
      new MutationObserver(sync).observe(bottom, {
        subtree: true, childList: true, characterData: true, attributeFilter: ['disabled']
      });
      sync();
    }
  }
  // Tables appear on demand when users open a tab.
  new MutationObserver(changes => {
    if (changes.some(change => change.target.nodeName !== 'TBODY')) attach();
  }).observe(report, {childList: true, subtree: true});
  attach();
})();
