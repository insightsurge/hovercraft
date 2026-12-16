// hovercraft's own layer for pins, on top of the hovercraft tip engine; it never changes the engine. The engine pins an item that
// carries its pin attribute and draws the pinned tip with its own close button. A hint (the tip that shows on hover or
// focus) is read-only for a screen reader, so a pin button cannot live inside it. This file draws a small strip of
// buttons over the hint's top-right corner as a separate element, gives the keyboard a pin key, and pins a hint that
// holds a Shiny output once the pointer rests in it (see REST). It uses only the
// engine's public doors: the hint event, `pin(el, { by, via })`, the part mark (an element that carries it counts as
// part of the hint, so the pointer moving onto it does not close the hint, and moving off it closes the hint the way a
// pointer leaving the hint does) and the hint box's class. R gives the names as data in a <meta name="hovercraft-pin-config">, so none is typed here twice and nothing is inline.
(() => {
  if (window.HovercraftPin) return;

  let names = null;
  // A <meta>'s content is base64 of JSON (see tip_meta_value() in R/runtime.R).
  const decode = (content) =>
    JSON.parse(new TextDecoder().decode(Uint8Array.from(atob(content), (c) => c.charCodeAt(0))));
  const STRIP = 'hovercraft-pin-strip';
  // How long a strip stays after its hint was told to close, so it fades with the hint and never outlives it.
  const LINGER = 600;
  // What is open now: the strip, the hint it sits on, the item the hint is for, the frame loop that follows the hint, and
  // what was last written to the strip.
  let open = null;
  // The item whose hint is on show now, for any tip (a hover or a focus opens it), or null. The pin key acts on it, since it
  // is the tip the reader sees; it is cleared the moment the hint is told to close, not when it has faded.
  let shown = null;

  const hintBox = (doc) => doc.querySelector(`.${names.css}:not(.${names.css}-pin)`);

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

  const stripOf = (doc, hint, item) => {
    const strip = doc.createElement('div');
    strip.className = STRIP;
    strip.setAttribute(names.attributes.part, '');
    const pin = doc.createElement('button');
    pin.type = 'button';
    pin.className = `${STRIP}-button ${STRIP}-pin`;
    // A pointer and a tap use this button; the keyboard uses the pin key, which the tagged item announces. The button has
    // a name for a pointer user's screen reader and no `title`, which would stack a second tooltip on the tip.
    pin.setAttribute('aria-label', (window.HovercraftRuntime?.labels?.(item) ?? names.labels).pin ?? names.labels.pin);
    pin.tabIndex = -1;
    strip.append(pin);
    // A hint in the top layer (a modal) needs the strip there as well, or the hint would cover it.
    if (hint.hasAttribute('popover') && typeof strip.showPopover === 'function')
      strip.setAttribute('popover', 'manual');
    return { strip, pin };
  };

  // Writes a style only when it differs from what was written last, so a still hint costs no style invalidation.
  const put = (key, value) => {
    if (open.written[key] === value) return;
    open.written[key] = value;
    open.strip.style[key] = value;
  };

  // The strip follows the hint's rectangle and appearance. The engine sends no event when a hint moves, grows, fades or is
  // clamped to the window, so they are read on animation frames, only while a hint with a strip is open.
  const place = () => {
    if (!open) return;
    const { strip, hint } = open;
    const view = hint.ownerDocument.defaultView;
    const style = view.getComputedStyle(hint);
    const faded = hint.hidden || !hint.isConnected || (open.closing && parseFloat(style.opacity) < 0.02);
    if (faded) return close();
    const box = hint.getBoundingClientRect();
    const own = strip.getBoundingClientRect();
    const edge = parseFloat(style.borderTopWidth) || 0;
    const inset = 2;
    const left = style.direction === 'rtl' ? box.left + edge + inset : box.right - edge - inset - own.width;
    put('left', `${Math.round(left)}px`);
    put('top', `${Math.round(box.top + edge + inset)}px`);
    put('color', style.color);
    // The strip is the hint's corner: it fades and slides with the hint, and never shows before or after it.
    put('opacity', style.opacity);
    open.frame = view.requestAnimationFrame(place);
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
    if (!open || open.closing || !open.hint.matches(':hover')) return;
    const { hint, item } = open;
    const doc = hint.ownerDocument;
    if (!hint.querySelector(`.${names.output}`) || !item.isConnected) return;
    if (item.matches(':disabled, [aria-disabled="true"]') || window.HovercraftTable?.opensInPlace?.(item)) return;
    if (doc.querySelector(`.${names.css}-pin:not([hidden])`)) return;
    pinItem(item, 'command');
  };
  const onOver = (event) => {
    if (!open || open.closing || event.pointerType === 'touch' || !open.hint.contains(event.target)) return stopRest();
    if (!rest) rest = setTimeout(restPin, REST);
  };

  function close() {
    if (!open) return;
    const { strip, hint, frame } = open;
    stopRest();
    hint.ownerDocument.defaultView.cancelAnimationFrame(frame);
    clearTimeout(open.linger);
    hint.removeAttribute('data-hovercraft-pin-room');
    strip.remove();
    open = null;
  }

  // A row that opens in place has a panel made for it by the table script (inst/table/table.js); the engine draws the pinned
  // tip into it. A pin that did not happen leaves no panel behind.
  const pinItem = (item, via) => {
    const into = window.HovercraftTable?.panelFor?.(item);
    const pinned = window[names.global].pin(item, into ? { by: 'reader', via, into } : { by: 'reader', via });
    if (into && !pinned) window.HovercraftTable.dropPanel(item.getAttribute(names.attributes.id));
    return pinned;
  };

  const show = (item) => {
    const doc = item.ownerDocument;
    const hint = hintBox(doc);
    close();
    if (!hint || hint.hidden || item.matches(':disabled, [aria-disabled="true"]')) return;
    const { strip, pin } = stripOf(doc, hint, item);
    // A click on the button pins the item without a click on the item: the item's own click (a row's selection) never runs.
    pin.addEventListener('click', (e) => {
      e.stopPropagation();
      pinItem(item, e.detail === 0 ? 'key' : 'click');
    });
    hint.parentNode.append(strip);
    if (strip.hasAttribute('popover')) {
      try {
        strip.showPopover();
      } catch {
        strip.removeAttribute('popover');
      }
    }
    // Room for the strip in the first block of the hint, so the words never run under it.
    hint.setAttribute('data-hovercraft-pin-room', '');
    open = { strip, hint, item, frame: 0, linger: 0, closing: false, written: {} };
    place();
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

  // The hint event is sent at the item and bubbles: a hint that opens for a pinnable item gets the strip, one for
  // any other item drops an open strip at once, and one that closes lets the strip go once the hint has faded.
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
    else if (detail?.state === 'shown') close();
    else if (detail?.state === 'hidden' && open) {
      stopRest();
      open.closing = true;
      open.strip.style.pointerEvents = 'none';
      clearTimeout(open.linger);
      open.linger = setTimeout(close, LINGER);
    }
  };

  // The pin key: a single letter. It pins the item whose tip is shown while the pointer is on that item (the tip the
  // reader sees); a tip that is still fading after the pointer left, or one a tap or tip_show() opened, does not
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
    const hovered = shown?.matches(':hover') ? shown : null;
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
  const ownsEscape = (el) => editable(el) || !!el?.closest?.('[aria-expanded="true"], .dropdown-menu.show');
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

  window.HovercraftPin = Object.freeze({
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
      document.addEventListener('focusin', () => {
        held = null;
      });
    },
    // The door for the More button of `tip_more(pin = TRUE)` (inst/more/more.js): pin an item as the pin button does.
    pin: (item, via) => !!names && pinItem(item, via),
  });
  const meta = document.querySelector('meta[name="hovercraft-pin-config"]');
  if (meta) window.HovercraftPin.start(decode(meta.content));
})();
