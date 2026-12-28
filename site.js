// The tabs of the examples.  Without this script all examples are shown.
{
  const list = document.querySelector('.tabs'), tabs = [...list?.children ?? []];
  const show = tab => tabs.forEach(t => {
    const on = t === tab;
    t.setAttribute('aria-selected', on);
    t.tabIndex = on ? 0 : -1;
    const panel = document.getElementById(t.getAttribute('aria-controls'));
    panel.hidden = !on;
    panel.querySelector('h3').hidden = true;
  });
  if (list) {
    list.hidden = false;
    show(tabs[0]);
    list.addEventListener('click', e => { if (tabs.includes(e.target)) show(e.target); });
    list.addEventListener('keydown', e => {
      const step = { ArrowRight: 1, ArrowLeft: -1 }[e.key];
      if (!step) return;
      const next = tabs[(tabs.indexOf(e.target) + step + tabs.length) % tabs.length];
      show(next);
      next.focus();
    });
  }
}
