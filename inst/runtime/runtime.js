// hovercraft's start script, on top of the hovercraft tip engine; it never changes the engine. It attaches the engine to the page,
// starts the Shiny layer and runs the operations the page carries as data: defining a template, parking an output, setting
// the page's preset. Nothing here is inline: R gives the names in a <meta name="hc-config">, and the operations in
// <meta name="hc-ops"> or <script type="application/json" data-hc-ops>, which a browser does not run, so a
// strict Content-Security-Policy (`script-src 'self'; style-src 'self'`) allows the page.
(() => {
  if (window.Hovercraft?.runtime) return;
  if (typeof window.Hovercraft?.register !== 'function') {
    console.warn(
      'hovercraft: the runtime script needs the hovercraft tip engine loaded before it, and it was not, so the script is left out.',
    );
    return;
  }
  // A <meta>'s content is base64 of JSON (see tip_meta_value() in R/runtime.R).
  const decode = (content) =>
    JSON.parse(new TextDecoder().decode(Uint8Array.from(atob(content), (c) => c.charCodeAt(0))));
  const config = (() => {
    const meta = document.querySelector('meta[name="hc-config"]');
    return meta ? decode(meta.content) : null;
  })();
  if (!config) return;

  const engine = window[config.global];
  const layer = () => engine?.shiny;

  // How many pins stay open. The engine reads one number from the page's root; the layer counts the rest. `app` is the
  // app's limit (`use_hovercraft(max_pins =)`, the first one that is given holds), `own` the tables with a count of their
  // own, by the table's id. With any table of its own the engine's limit is its cap, ten, and the layer closes the oldest
  // pin of a pool that has gone past its limit: a table's pool is its own rows, the app's is every other pin.
  const root = document.documentElement;
  const pinning = { app: 1, set: false, own: new Map() };
  const keysOff = new Set();
  let keysSeen = false;
  const syncPins = () => root.setAttribute(config.attributes.pins, String(pinning.own.size ? 10 : pinning.app));
  // A table's pool is its rows: the tip id of a row is `<table>/row/<n>`. (A table that goes away leaves its count
  // behind with no pins in it, which costs nothing.)
  const poolOf = (id) => {
    for (const table of pinning.own.keys()) if (id.startsWith(`${table}/row/`)) return table;
    return null;
  };
  // The tagged item of a tip id: the id the tip was given, else the tag's own id (the engine's own fallback).
  const itemOf = (id) => {
    for (const el of document.querySelectorAll(`[${config.attributes.id}]`))
      if (el.getAttribute(config.attributes.id) === id) return el;
    return document.getElementById(id);
  };
  // A pin that went past its pool's limit: the pool's oldest pins close, never the one that just opened.
  const onTip = (event) => {
    const detail = event.detail;
    if (!pinning.own.size || detail?.state !== 'pinned' || !Array.isArray(detail.ids)) return;
    const pool = poolOf(String(detail.id));
    const limit = pool === null ? pinning.app : pinning.own.get(pool);
    const members = detail.ids.map(String).filter((id) => poolOf(id) === pool);
    for (const id of members.slice(0, Math.max(0, members.length - limit))) {
      const el = itemOf(id);
      if (!el) continue;
      // The engine's own limit closes a pin as "replaced", by whoever pinned the new one: the Shiny layer says the same
      // for this one, though the door gives the close no reason of its own.
      layer()?.replaced(id, { by: detail.by ?? 'reader', via: detail.via ?? null });
      engine?.close(el);
    }
  };
  document.addEventListener(config.events.tip, onTip);
  // The announcement of a key goes with the key: an item that says "P" pins it, "M" opens its long form, and `aria-keyshortcuts`
  // is a list of keys ("P M", or a page's own "Alt+R P"). When a key is off, only its token goes, from every tip's item, and
  // the attribute goes when no token is left. The letters are those the pin and More scripts are configured with (their
  // <meta> may arrive after this script, so they are read when needed); a page without that config has the built-in ones.
  const KEY_CONFIG = { pin: ['p', 'hc-pin-config'], more: ['m', 'hc-more-config'] };
  const letterOf = (name) => {
    const [builtIn, meta] = KEY_CONFIG[name];
    const found = document.querySelector(`meta[name="${meta}"]`);
    try {
      return String((found && decode(found.content).key) || builtIn).toLowerCase();
    } catch {
      // A config the page's author wrote by hand: the built-in letter stays.
      return builtIn;
    }
  };
  const ITEM = ['id', 'pin', 'more', 'moreTemplate', 'held', 'heldTemplate']
    .map((name) => `[${config.attributes[name]}][aria-keyshortcuts]`)
    .join(', ');
  const stripKeys = (node) => {
    if (!keysOff.size) return;
    const letters = new Set([...keysOff].filter((name) => KEY_CONFIG[name]).map(letterOf));
    const items = node.matches?.(ITEM) ? [node] : [];
    for (const el of [...items, ...(node.querySelectorAll?.(ITEM) ?? [])]) {
      const before = el.getAttribute('aria-keyshortcuts').trim().split(/\s+/);
      const left = before.filter((key) => !letters.has(key.toLowerCase()));
      if (left.length === before.length) continue;
      if (left.length) el.setAttribute('aria-keyshortcuts', left.join(' '));
      else el.removeAttribute('aria-keyshortcuts');
    }
  };

  // The pin listener is registered before the Shiny layer's, so a pin that goes past its pool's limit has closed the
  // oldest one before the layer hears of the new pin: `_pinned` is never over the limit.
  engine?.attach(document);
  // The pin button in a hint's corner: the engine draws it, for every item that can pin, once the page asks.
  engine?.tooltip?.({ tooltip_pin_handle: true }, root);
  layer()?.start(config);

  // The words the page shows itself. A scope (the page's root, or a tag that `tip_on(labels = )` marked) holds its words as
  // JSON in an attribute. The engine takes its own keys for the scope, which it applies to the tag and what is inside it;
  // its keys are read from the engine, so none is typed here. The words of hovercraft's own scripts (the pin button, the
  // "Less" button) are answered by `labels(el)`, which reads the scopes from the element up, the nearest word winning.
  const labelsAttribute = config.attributes.labels;
  const readLabels = (node) => {
    const text = node.getAttribute?.(labelsAttribute);
    if (!text) return null;
    try {
      const words = JSON.parse(text);
      return words && typeof words === 'object' && !Array.isArray(words) ? words : null;
    } catch {
      return null;
    }
  };
  // The engine's keys, read once: they are the same for every scope.
  let keysOfEngine = null;
  const engineKeys = () => {
    keysOfEngine ??= Object.keys(engine?.tooltip?.(null, root)?.tooltip_labels ?? {});
    return keysOfEngine;
  };
  const labelsApplied = new WeakMap();
  // A scope's icons, as HTML by button, in an attribute of their own: the engine takes them all, the nearest scope
  // winning, so they need no sorting here.
  const iconsAttribute = config.attributes.icons;
  const readIcons = (node) => {
    try {
      const icons = JSON.parse(node.getAttribute?.(iconsAttribute) ?? 'null');
      return icons && typeof icons === 'object' && !Array.isArray(icons) ? icons : null;
    } catch {
      return null;
    }
  };
  const iconsApplied = new WeakMap();
  const applyIcons = (node) => {
    const text = node.getAttribute(iconsAttribute);
    // The attribute taken off takes its icons off too.
    if (text === null) {
      if (iconsApplied.delete(node)) engine.tooltip({ tooltip_icons: null }, node);
      return;
    }
    const icons = readIcons(node);
    if (!icons || iconsApplied.get(node) === text) return;
    iconsApplied.set(node, text);
    engine.tooltip({ tooltip_icons: icons }, node);
  };
  // A scope's motion, by the engine's keys, in an attribute like the icons': the parts CSS cannot carry.
  const motionAttribute = config.attributes.motion;
  const readMotion = (node) => {
    try {
      const motion = JSON.parse(node.getAttribute?.(motionAttribute) ?? 'null');
      return motion && typeof motion === 'object' && !Array.isArray(motion) ? motion : null;
    } catch {
      return null;
    }
  };
  const motionApplied = new WeakMap();
  const applyMotion = (node) => {
    const text = node.getAttribute(motionAttribute);
    if (text === null) {
      if (motionApplied.delete(node)) engine.tooltip({ tooltip_motion: null }, node);
      return;
    }
    const motion = readMotion(node);
    if (!motion || motionApplied.get(node) === text) return;
    motionApplied.set(node, text);
    engine.tooltip({ tooltip_motion: motion }, node);
  };
  const applyLabels = (node) => {
    const text = node.getAttribute(labelsAttribute);
    const words = readLabels(node);
    if (!words || labelsApplied.get(node) === text) return;
    labelsApplied.set(node, text);
    const mine = Object.fromEntries(
      engineKeys().flatMap((key) => (typeof words[key] === 'string' ? [[key, words[key]]] : [])),
    );
    if (Object.keys(mine).length) engine.tooltip({ tooltip_labels: mine }, node);
  };
  const labels = (el) => {
    const out = { ...config.labels };
    const scopes = [];
    for (let node = el; node; node = node.parentElement) {
      const words = readLabels(node);
      if (words) scopes.push(words);
    }
    while (scopes.length) {
      for (const [key, word] of Object.entries(scopes.pop())) if (typeof word === 'string') out[key] = word;
    }
    return out;
  };
  // Added to the engine's global here, before the first scan and before the observer and the DOMContentLoaded listener
  // below, so a second load of this script stops at the guard above and installs nothing twice.
  window.Hovercraft.register('runtime', Object.freeze({ version: config.global, labels }));

  const cssDone = new Set();
  const addCss = (text) => {
    if (typeof CSSStyleSheet === 'function' && 'adoptedStyleSheets' in document) {
      const sheet = new CSSStyleSheet();
      sheet.replaceSync(text);
      document.adoptedStyleSheets = [...document.adoptedStyleSheets, sheet];
    } else {
      // A browser without constructed style sheets: a <style> element, which only a policy on inline style would block.
      const style = document.createElement('style');
      style.textContent = text;
      document.head.append(style);
    }
  };

  const run = {
    define: (op) => engine.define(op.name, op.blocks),
    park: (op) => layer()?.park(op.id),
    parkHtml: (op) => layer()?.parkHtml(op.html),
    // CSS that R made from a theme or a style: a constructed style sheet, which a policy that allows no inline style
    // allows, as it blocks a <style> element and a `style` attribute. Once for each text.
    css: (op) => {
      if (cssDone.has(op.id)) return;
      cssDone.add(op.id);
      addCss(op.text);
    },
    maxPins: (op) => {
      if (!pinning.set) {
        pinning.set = true;
        pinning.app = op.value;
        syncPins();
      } else if (op.value !== pinning.app) {
        console.warn(
          `Hovercraft: use_hovercraft(max_pins = ${op.value}) came after max_pins = ${pinning.app}; the first value holds.`,
        );
      }
    },
    tablePins: (op) => {
      pinning.own.set(op.id, op.max);
      syncPins();
    },
    keys: (op) => {
      const off = [...(op.off ?? [])].sort().join(' ');
      if (keysSeen && off !== [...keysOff].sort().join(' ')) {
        console.warn(`Hovercraft: use_hovercraft(keys = ) came after another keys setting; the first one holds.`);
        return;
      }
      keysSeen = true;
      for (const key of op.off ?? []) keysOff.add(key);
      root.setAttribute(config.attributes.keysOff, [...keysOff].join(' '));
      stripKeys(document);
    },
    // The page's words: merged into the root's, a later word over an earlier one.
    labels: (op) => {
      root.setAttribute(labelsAttribute, JSON.stringify({ ...readLabels(root), ...op.labels }));
      applyLabels(root);
    },
    // The page's icons: merged into the root's, a later icon over an earlier one.
    icons: (op) => {
      root.setAttribute(iconsAttribute, JSON.stringify({ ...readIcons(root), ...op.icons }));
      applyIcons(root);
    },
    // The page's motion: merged into the root's, a later part over an earlier one.
    motion: (op) => {
      root.setAttribute(motionAttribute, JSON.stringify({ ...readMotion(root), ...op.motion }));
      applyMotion(root);
    },
    // The page's own style: attributes on the page's root, which the engine reads before its settings.
    page: (op) => {
      for (const name of op.clear ?? []) document.documentElement.removeAttribute(name);
      for (const [name, value] of Object.entries(op.attributes ?? {}))
        document.documentElement.setAttribute(name, value);
    },
  };

  const SOURCES = 'meta[name="hc-ops"], script[type="application/json"][data-hc-ops]';
  const done = new WeakSet();
  // One element's operations, once. A malformed block is one the page's author wrote by hand: say so, and go on.
  const read = (element) => {
    if (done.has(element)) return;
    done.add(element);
    try {
      for (const op of element.matches('meta') ? decode(element.content) : JSON.parse(element.textContent))
        run[op.op]?.(op);
    } catch (error) {
      console.warn(`Hovercraft: an operation could not be run: ${error.message}`);
    }
  };
  const scan = (node) => {
    if (node.nodeType !== 1) return;
    stripKeys(node);
    if (node.matches(SOURCES)) read(node);
    for (const element of node.querySelectorAll(SOURCES)) read(element);
    if (node.hasAttribute(labelsAttribute)) applyLabels(node);
    for (const element of node.querySelectorAll(`[${labelsAttribute}]`)) applyLabels(element);
    if (node.hasAttribute(iconsAttribute)) applyIcons(node);
    for (const element of node.querySelectorAll(`[${iconsAttribute}]`)) applyIcons(element);
    if (node.hasAttribute(motionAttribute)) applyMotion(node);
    for (const element of node.querySelectorAll(`[${motionAttribute}]`)) applyMotion(element);
  };

  // What is in the page now, what the parser adds, and what Shiny adds later (a dependency's <meta> in the head, a
  // renderUI() result in the body).
  scan(document.documentElement);
  // The pin key's announcement is written on rows after they are drawn (a table's script does it on a frame), so the
  // attribute is watched too.
  new MutationObserver((records) => {
    for (const record of records) {
      // A table's script writes a row's attributes after the row is drawn.
      if (record.attributeName === iconsAttribute) applyIcons(record.target);
      else if (record.attributeName === motionAttribute) applyMotion(record.target);
      else if (record.type === 'attributes') stripKeys(record.target);
      for (const node of record.addedNodes) scan(node);
    }
  }).observe(document.documentElement, {
    childList: true,
    subtree: true,
    attributes: true,
    attributeFilter: ['aria-keyshortcuts', iconsAttribute, motionAttribute],
  });
  document.addEventListener('DOMContentLoaded', () => scan(document.documentElement));
})();
