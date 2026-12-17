// hovercraft's own layer for the pulse, on top of the hovercraft tip engine; it never changes the engine. R marks an item
// with the pulse attribute; the stylesheet draws the glow. This file staggers the glow of items that start together, and
// stops one item's glow when a pointer or the keyboard comes to it (its tip opens then). Nothing is stored: a new visit
// starts every glow again, and an item drawn again in the same visit (a table row that pages back in) stays quiet. R gives
// the names as data in a <meta name="hovercraft-pulse-config">.
(() => {
  if (window.HovercraftPulse) return;

  const decode = (content) =>
    JSON.parse(new TextDecoder().decode(Uint8Array.from(atob(content), (c) => c.charCodeAt(0))));
  const STEP = 0.4;
  const BEATS = 6;
  let names = null;
  let started = 0;
  // Items that have had their glow stopped, by their tip id where they have one, else by the element itself.
  const quiet = new Set();
  const quietEls = new WeakSet();

  const key = (el) => el.getAttribute(names.id);
  const isQuiet = (el) => (key(el) ? quiet.has(key(el)) : quietEls.has(el));
  const stop = (el) => {
    if (key(el)) quiet.add(key(el));
    else quietEls.add(el);
    el.setAttribute(names.pulse, 'seen');
  };
  const dress = (el) => {
    if (el.getAttribute(names.pulse) !== 'true') return;
    if (isQuiet(el)) {
      el.setAttribute(names.pulse, 'seen');
      return;
    }
    if (!el.style.animationDelay) el.style.animationDelay = `${(started++ % BEATS) * STEP}s`;
  };
  const scan = (node) => {
    if (node.nodeType !== 1) return;
    if (node.matches(`[${names.pulse}]`)) dress(node);
    for (const el of node.querySelectorAll(`[${names.pulse}]`)) dress(el);
  };
  const reach = (event) => {
    const el = event.target?.closest?.(`[${names.pulse}="true"]`);
    if (el) stop(el);
  };

  window.HovercraftPulse = Object.freeze({
    start: (config) => {
      if (names) return;
      names = config;
      scan(document.documentElement);
      new MutationObserver((records) => {
        for (const record of records) {
          if (record.type === 'attributes') dress(record.target);
          for (const node of record.addedNodes) scan(node);
        }
      }).observe(document.documentElement, {
        childList: true,
        subtree: true,
        attributes: true,
        attributeFilter: [names.pulse],
      });
      document.addEventListener('pointerover', reach, true);
      document.addEventListener('focusin', reach, true);
    },
  });
  const meta = document.querySelector('meta[name="hovercraft-pulse-config"]');
  if (meta) window.HovercraftPulse.start(decode(meta.content));
})();
