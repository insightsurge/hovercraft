// hovercraft's own layer for pins, on top of the hovercraft tip engine; it never changes the engine. The engine pins an item that
// carries its pin attribute, draws the pinned tip with its own close button, and draws the pin button in the hint's corner
// (inst/runtime/runtime.js turns it on). This file gives the keyboard a pin key, pins a hint that holds a Shiny output once
// the pointer rests in it (see REST), and pins a table row that opens in place into its panel. It uses only the engine's
// public doors: the hint event, `pin(el, { by, via })`, the part mark (an element that carries it counts as part of the
// tip) and the box and button classes. R gives the names as data in a <meta name="hc-pin-config">, so none is
// typed here twice and nothing is inline.
(() => {
  if (window.Hovercraft?.pins) return;
  if (typeof window.Hovercraft?.register !== 'function') {
    console.warn(
      'hovercraft: the pin script needs the hovercraft tip engine loaded before it, and it was not, so the script is left out.',
    );
    return;
  }

  let names = null;
  // A <meta>'s content is base64 of JSON (see tip_meta_value() in R/runtime.R).
  const decode = (content) =>
    JSON.parse(new TextDecoder().decode(Uint8Array.from(atob(content), (c) => c.charCodeAt(0))));
  // What is open now: the hint of an item that can pin, and that item.
  let open = null;
  // The item whose hint is on show now, for any tip (a hover or a focus opens it), or null. The pin key acts on it, since it
  // is the tip the reader sees; it is cleared the moment the hint is told to close, not when it has faded.
  let shown = null;

  const hintBox = (doc) => doc.querySelector(`.${names.css}:not(.${names.css}-pin)`);
  // Is the pointer on this item, or on the hint it shows? The hint is drawn elsewhere in the page, not inside the item, so
  // a pointer on it leaves the item without :hover: a reader who moved onto the hint to read it, or a pointer that has not
  // moved while a tip that slides in (the modern preset's rise) was drawn under it.
  const pointerOn = (item) => {
    const box = hintBox(item.ownerDocument);
    return item.matches(':hover') || (!!box && !box.hidden && box.matches(':hover'));
  };

  // Does the reader's key press land in a field, where a letter is a letter? A box, a radio or a button takes no letters.
  // FIELD is the same line in inst/more/more.js and must stay identical (a test compares them).
  const FIELD =
    'textarea, select, [contenteditable]:not([contenteditable="false"]), [role="textbox"], [role="combobox"], [role="searchbox"], [role="spinbutton"], input:not([type="checkbox"]):not([type="radio"]):not([type="button"]):not([type="submit"]):not([type="reset"]):not([type="range"]):not([type="color"]):not([type="file"]):not([type="image"])';
  const editable = (el) => !!el?.closest?.(FIELD);
  // The element that really holds the focus, also inside an open shadow root, where the page's activeElement is the host.
  const deepFocus = (el) => {
    let at = el;
    while (at?.shadowRoot?.activeElement) at = at.shadowRoot.activeElement;
    return at;
  };

  // Pin on rest. A hint is read-only: a click in it closes it. A hint that holds a Shiny output (a chart, a table, inputs)
  // is there to be used, so once the pointer has rested in it for REST ms the tip pins by itself and the click that
  // follows lands in a pinned tip. Not for a touch (a tap is a click), not while another tip is pinned (the pin would
  // replace it without the reader asking), and not for a row that opens in place, whose pin is drawn under the row and
  // would move the content away from the pointer.
  const REST = 250;
  let rest = 0;
  const stopRest = () => {
    clearTimeout(rest);
    rest = 0;
  };
  const restPin = () => {
    rest = 0;
    if (!open?.hint.matches(':hover')) return;
    const { hint, item } = open;
    const doc = hint.ownerDocument;
    if (!hint.querySelector(`.${names.output}`) || !item.isConnected) return;
    if (item.matches(':disabled, [aria-disabled="true"]') || window.Hovercraft?.table?.opensInPlace?.(item)) return;
    if (doc.querySelector(`.${names.css}-pin:not([hidden])`)) return;
    pinItem(item, 'command');
  };
  // A pointer on the corner buttons does not count: the pin would put Close or More under the click that follows.
  const onOver = (event) => {
    const inHint = open?.hint.contains(event.target) && !event.target.closest?.(`.${names.css}-buttons`);
    if (!inHint || event.pointerType === 'touch') return stopRest();
    if (!rest) rest = setTimeout(restPin, REST);
  };

  function close() {
    stopRest();
    open = null;
  }

  // A row that opens in place has a panel made for it by the table script (inst/table/table.js); the engine draws the pinned
  // tip into it. A pin that did not happen leaves no panel behind.
  const pinItem = (item, via) => {
    const into = window.Hovercraft?.table?.panelFor?.(item);
    const pinned = window[names.global].pin(item, into ? { by: 'reader', via, into } : { by: 'reader', via });
    if (into && !pinned) window.Hovercraft.table.dropPanel(item.getAttribute(names.attributes.id));
    return pinned;
  };

  // The hint of an item that can pin is on show: it can pin on rest, and its pin button is watched.
  const show = (item) => {
    const hint = hintBox(item.ownerDocument);
    close();
    if (!hint || hint.hidden || item.matches(':disabled, [aria-disabled="true"]')) return;
    open = { hint, item };
  };

  // The engine draws the pin button in the hint and pins with it, but a row that opens in place is pinned into its panel,
  // which the engine cannot make. This runs first (capture, on the document) and pins such a row itself.
  const onHandle = (event) => {
    const handle = event.target?.closest?.(`.${names.css}-handle`);
    if (!open || !handle || !open.hint.contains(handle)) return;
    if (!window.Hovercraft?.table?.opensInPlace?.(open.item)) return;
    event.stopPropagation();
    pinItem(open.item, 'click');
  };

  // A tip pins under a pointer that has not moved (the pin button, the More button, a key): the hint leaves from under
  // it, the page moves, and the browser sends a pointer-over for what is under the pointer now, often another table
  // row, whose hint would open over the new pin and take a click meant for it. So until the pointer has moved more
  // than STILL pixels from where it was when the tip pinned, a hint the pointer opens is closed at once (#261), or until
  // that pin closes.
  const STILL = 6;
  let pointerAt = null;
  let stillAt = null;
  const onPointer = (event) => {
    pointerAt = [event.clientX, event.clientY];
    if (stillAt && Math.hypot(pointerAt[0] - stillAt[0], pointerAt[1] - stillAt[1]) > STILL) stillAt = null;
  };
  const onTip = (event) => {
    const state = event.detail?.state;
    if (state === 'pinned' && pointerAt) stillAt = [...pointerAt];
    // A pin that closes leaves nothing for a hint to open over; a pin that replaces it pins right after (the engine
    // closes the old one first), and sets the point again.
    else if (state === 'closed') stillAt = null;
  };

  // The hint event is sent at the item and bubbles: a hint that opens for a pinnable item is watched, and one that closes
  // or opens for any other item is not.
  const onHint = (event) => {
    const detail = event.detail;
    if (detail?.state === 'shown' && detail.via === 'pointer' && stillAt) {
      queueMicrotask(() => window[names.global].hide());
      return;
    }
    const item = event.target?.closest?.(`[${names.attributes.pin}]`);
    if (shown && !shown.isConnected) shown = null;
    if (detail?.state === 'shown') shown = event.target;
    else if (detail?.state === 'hidden' && shown === event.target) shown = null;
    if (detail?.state === 'shown' && item && event.target === item) show(item);
    else if (detail?.state === 'shown' || detail?.state === 'hidden') close();
  };

  // The pin key: a single letter. It pins the item whose tip is shown while the pointer is on that item or on its hint (the
  // tip the reader sees); a tip that is still fading after the pointer left, or one a tap or tip_show() opened, does not
  // count. With the focus on one item and the pointer on another, the item under the pointer wins; an item that is
  // pinned and holds the focus keeps the key; otherwise the item that holds the focus. It never acts while the focus
  // is in a field, and a key held down pins once. Where the page switches the key off, it does nothing. A key event
  // with no key (the browser's autofill sends them) is none of ours.
  const onKey = (event) => {
    if (typeof event.key !== 'string' || event.key.toLowerCase() !== names.key || event.repeat) return;
    // The page can switch the letter key off (`use_hovercraft(keys = c(pin = FALSE))`); the button stays.
    if (document.documentElement.getAttribute(names.attributes.keysOff)?.split(/\s+/).includes('pin')) return;
    if (event.ctrlKey || event.metaKey || event.altKey || event.isComposing || event.defaultPrevented) return;
    if (shown && !shown.isConnected) shown = null;
    const active = event.target?.ownerDocument?.activeElement ?? event.target;
    const focused = active?.closest?.(`[${names.attributes.pin}]`);
    // The item under the pointer whose tip is shown, itself and never an ancestor of it: the key acts on the tip that is seen.
    const hovered = shown && pointerOn(shown) ? shown : null;
    const hinted = hovered?.hasAttribute(names.attributes.pin) ? hovered : null;
    const item = focused?.getAttribute(names.attributes.open) === 'pin' ? focused : hovered ? hinted : focused;
    if (!item || editable(deepFocus(active)) || item.matches(':disabled, [aria-disabled="true"]')) return;
    if (pinItem(item, 'key')) event.preventDefault();
  };

  // Escape in a pinned tip belongs first to what the reader is working in: a field (a text box, a selectize, a date) or a
  // widget whose list is open (its control says `aria-expanded="true"`, or the focus is in an open Bootstrap menu). The
  // widget closes its own list and the tip stays; a second Escape there, with nothing typed or moved in between, closes
  // the tip, as Escape does anywhere else in it. The engine leaves a key alone once it is `defaultPrevented`, and this
  // listener runs first (capture, on the document), so the widget still gets the key.
  let held = null;
  // The tip's own corner buttons are not such a widget: More there says `aria-expanded` and has no list to close.
  const ownsEscape = (el) =>
    editable(el) ||
    (!el?.closest?.(`.${names.css}-buttons`) && !!el?.closest?.('[aria-expanded="true"], .dropdown-menu.show'));
  const onEscape = (event) => {
    if (event.key !== 'Escape') {
      held = null;
      return;
    }
    if (event.isComposing || event.defaultPrevented) return;
    const at = deepFocus(event.target?.ownerDocument?.activeElement ?? event.target);
    if (!at?.closest?.(`.${names.css}-pin`) || !ownsEscape(at) || held === at) {
      held = null;
      return;
    }
    held = at;
    event.preventDefault();
  };

  // A widget's list that the widget moves to <body> (POPUPS; pin.css lists the same two selectors to lift them above the
  // tips) is outside the pinned tip, so the engine would close the tip on a click there: an airDatepickerInput's month
  // arrow, a selectize that stays open. While a tip is pinned, the list carries the part mark for the length of
  // the click; this listener runs first (capture, on the document) and the engine's outside check runs after it.
  const POPUPS = 'body > .selectize-dropdown, body > .air-datepicker-global-container';
  const onPopupClick = (event) => {
    const popup = event.target?.closest?.(POPUPS);
    const doc = event.target?.ownerDocument;
    if (!popup || popup.hasAttribute(names.attributes.part)) return;
    if (!doc?.querySelector(`.${names.css}-pin:not([hidden])`)) return;
    popup.setAttribute(names.attributes.part, '');
    setTimeout(() => popup.removeAttribute(names.attributes.part), 0);
  };

  window.Hovercraft.register(
    'pins',
    Object.freeze({
      start: (config) => {
        if (names) return;
        names = config;
        document.addEventListener(names.events.hint, onHint);
        document.addEventListener('keydown', onKey);
        document.addEventListener(names.events.tip, onTip);
        for (const type of ['pointermove', 'pointerdown', 'pointerover'])
          document.addEventListener(type, onPointer, true);
        document.addEventListener('pointerover', onOver, true);
        document.addEventListener('keydown', onEscape, true);
        document.addEventListener('click', onPopupClick, true);
        document.addEventListener('click', onHandle, true);
        document.addEventListener('focusin', () => {
          held = null;
        });
      },
      // The door for the More button of `tip_more(pin = TRUE)` (inst/more/more.js): pin an item as the pin button does.
      pin: (item, via) => !!names && pinItem(item, via),
    }),
  );
  const meta = document.querySelector('meta[name="hc-pin-config"]');
  if (meta) window.Hovercraft.pins.start(decode(meta.content));
})();
