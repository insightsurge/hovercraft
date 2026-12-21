// hovercraft's own layer for the pulse, on top of the hovercraft tip engine; it never changes the engine. R marks an item
// with the pulse attribute; the stylesheet draws the glow. This file staggers the glows of items that start together, and
// stops one item's glow when its tip opens (the engine's hint and pin events say so, whether a pointer, the keyboard or
// the app opened it) by writing the seen attribute; the pulse attribute itself is never touched, so a table that writes it
// again finds nothing changed. Nothing is stored: a new visit starts every glow again, and an item drawn again in the same visit (a
// table row that pages back in) stays quiet. R gives the names as data in a <meta name="hc-pulse-config">.
(() => {
  if (window.Hovercraft?.pulse) return;
  if (typeof window.Hovercraft?.register !== 'function') {
    console.warn(
      'hovercraft: the pulse script needs the hovercraft tip engine loaded before it, and it was not, so the script is left out.',
    );
    return;
  }

  const decode = (content) =>
    JSON.parse(new TextDecoder().decode(Uint8Array.from(atob(content), (c) => c.charCodeAt(0))));
  const STEP = 0.4;
  const BEATS = 5;
  let names = null;
  let LOOKS = [];
  let started = 0;
  // The beat an item starts at, kept so that a change of speed moves its delay with the cycle.
  const slots = new WeakMap();
  // Items that have had their glow stopped. An item with a tip id, a record or an id of its own is known by that, so a
  // table that draws it again on a new element, or gives its element to another row, is told apart; any other item is
  // known by its element.
  const quiet = new Set();
  const quietEls = new WeakSet();

  const key = (el) => {
    const id = el.getAttribute(names.id) || el.id;
    if (id) return `id:${id}`;
    const template = el.getAttribute(names.template);
    const record = el.getAttribute(names.record);
    return template && record ? `row:${template}:${record}` : null;
  };
  // A look, or a speed word, is the nearest one, walking up from the item: a word given by a style or by the item's own
  // word, or the one a preset carries. On one element a style's word beats the preset on it. A preset that carries none,
  // and the preset "none", say nothing, so the walk goes on; with nothing found the caller's default applies.
  const nearest = (el, attribute, carried, valid) => {
    for (let node = el; node?.nodeType === 1; node = node.parentElement) {
      const word = node.getAttribute(attribute);
      if (valid.includes(word)) return word;
      const preset = node.getAttribute(names.preset);
      if (preset && Object.hasOwn(carried ?? {}, preset) && valid.includes(carried[preset])) return carried[preset];
    }
    return null;
  };
  const lookOf = (el) => nearest(el, names.look, names.presetLooks, LOOKS) ?? 'glow';
  // The durations are the glow's own times multiplied by this, in the stylesheet: the speed of tip_motion(), by the
  // engine's multipliers. The default is `normal`, which leaves the times as they are.
  const speedOf = (el) =>
    names.speeds[nearest(el, names.speed, names.presetSpeeds, Object.keys(names.speeds)) ?? 'normal'];
  const isQuiet = (el) => {
    const k = key(el);
    return k ? quiet.has(k) : quietEls.has(el);
  };
  const stop = (el) => {
    const k = key(el);
    if (k) quiet.add(k);
    else quietEls.add(el);
    el.setAttribute(names.seen, '');
    el.style.removeProperty('--hc-pulse-delay');
  };
  const dress = (el) => {
    if (el.getAttribute(names.pulse) !== 'true') return;
    const speed = speedOf(el);
    el.setAttribute(names.shape, lookOf(el));
    el.style.setProperty('--hc-pulse-speed', speed);
    // Decided again each time an element is given another item (a table reuses its rows).
    if (isQuiet(el)) {
      el.setAttribute(names.seen, '');
      return;
    }
    el.removeAttribute(names.seen);
    // A negative delay starts each glow at once, at its own point of the beat. It is a share of the cycle, so it is
    // scaled by the speed as the times are: the glows stay as far apart in the cycle at any speed. A delay the app
    // wrote on the item itself is left alone.
    if (!slots.has(el) && !el.style.getPropertyValue('--hc-pulse-delay')) slots.set(el, started++ % BEATS);
    if (slots.has(el)) el.style.setProperty('--hc-pulse-delay', `${-slots.get(el) * STEP * speed}s`);
  };
  const scan = (node) => {
    if (node.nodeType !== 1) return;
    if (node.matches(`[${names.pulse}]`)) dress(node);
    for (const el of node.querySelectorAll(`[${names.pulse}]`)) dress(el);
  };
  // The item whose tip opened: the element itself, or the glowing control inside a wrapper that took over its tip while
  // the control is disabled.
  const opened = (event) => {
    const item = event.target;
    if (!item?.matches) return;
    const glowing = item.matches(`[${names.pulse}="true"]`)
      ? item
      : item.matches(`.${names.disabled}`)
        ? item.querySelector(`[${names.pulse}="true"]`)
        : null;
    if (glowing) stop(glowing);
  };

  window.Hovercraft.register(
    'pulse',
    Object.freeze({
      start: (config) => {
        if (names) return;
        names = config;
        LOOKS = config.looks;
        // What an item takes from the elements around it: a change of one reaches every item inside.
        const inherited = [names.look, names.speed, names.preset];
        scan(document.documentElement);
        new MutationObserver((records) => {
          for (const record of records) {
            if (record.type === 'attributes') {
              // A look or a speed that changed reaches the items inside it.
              if (inherited.includes(record.attributeName)) scan(record.target);
              else dress(record.target);
            }
            for (const node of record.addedNodes) scan(node);
          }
        }).observe(document.documentElement, {
          childList: true,
          subtree: true,
          attributes: true,
          attributeFilter: [names.pulse, ...inherited, names.id, names.template, names.record],
        });
        document.addEventListener(names.events.hint, (event) => {
          if (event.detail?.state === 'shown') opened(event);
        });
        document.addEventListener(names.events.tip, (event) => {
          if (event.detail?.state === 'pinned') opened(event);
        });
      },
    }),
  );
  const meta = document.querySelector('meta[name="hc-pulse-config"]');
  if (meta) window.Hovercraft.pulse.start(decode(meta.content));
})();
