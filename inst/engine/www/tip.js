// hovercraft tip engine 0.67.1, built from its source; do not edit.
(() => {
  const VERSION = '0.67.1';
  if (window.Hovercraft) return;
  const noted = new Set();
  const given = (v) => v !== null && v !== undefined;
  const isObject = (v) => v !== null && typeof v === 'object' && !Array.isArray(v);
  const kindOf = (v) => (v === null ? 'null' : Array.isArray(v) ? 'a list' : typeof v);
  const quoted = (v) => JSON.stringify(v) ?? String(v);
  const oneOf = (values) => values.map((v) => JSON.stringify(v)).join(', ');
  const didYouMean = () => '.';
  const stamp = (detail) => ({ ...detail });
  const num = (value) => (Number.isFinite(value) ? Number(value.toPrecision(12)) : value);

  function decimalParts(abs) {
    if (abs === 0) return { digits: '0', dot: 1 };
    const m = /^(\d+)(?:\.(\d+))?(?:[eE]([+-]?\d+))?$/.exec(String(abs));
    const raw = `${m[1]}${m[2] ?? ''}`;
    let dot = m[1].length + (m[3] ? Number(m[3]) : 0);
    let i = 0;
    while (i < raw.length && raw[i] === '0') i++;
    if (i === raw.length) return { digits: '0', dot: 1 };
    dot -= i;
    return { digits: raw.slice(i), dot };
  }

  function roundDecimalEven(digits, dot, places) {
    if (digits === '0') return { digits: '0', dot: 1 };
    const keepLen = dot + places;
    if (keepLen < 0) return { digits: '0', dot: 1 };
    if (keepLen >= digits.length) return { digits, dot };
    const first = digits[keepLen];
    const restNonZero = /[^0]/.test(digits.slice(keepLen + 1));
    const lastKept = keepLen === 0 ? 0 : Number(digits[keepLen - 1]);
    const roundUp = first > '5' || (first === '5' && (restNonZero || lastKept % 2 === 1));
    if (!roundUp) return keepLen === 0 ? { digits: '0', dot: 1 } : { digits: digits.slice(0, keepLen), dot };
    if (keepLen === 0) return { digits: '1', dot: 1 - places };
    const out = digits.slice(0, keepLen).split('');
    for (let i = out.length - 1; i >= 0; i--) {
      if (out[i] !== '9') {
        out[i] = String(Number(out[i]) + 1);
        return { digits: out.join(''), dot };
      }
      out[i] = '0';
    }
    return { digits: `1${out.join('')}`, dot: dot + 1 };
  }

  function formatDecimalParts(digits, dot, fixedDigits) {
    if (fixedDigits !== null) {
      if (digits === '0') return fixedDigits > 0 ? `0.${'0'.repeat(fixedDigits)}` : '0';
      let intPart = '0';
      let fracPart = '';
      if (dot <= 0) {
        fracPart = `${'0'.repeat(-dot)}${digits}`;
      } else if (dot >= digits.length) {
        intPart = `${digits}${'0'.repeat(dot - digits.length)}`;
      } else {
        intPart = digits.slice(0, dot);
        fracPart = digits.slice(dot);
      }
      if (fixedDigits === 0) return intPart;
      return `${intPart}.${fracPart.padEnd(fixedDigits, '0')}`;
    }
    const trimmed = digits.replace(/0+$/, '');
    if (!trimmed) return '0';
    if (dot < -5 || dot > 21) {
      const exp = dot - 1;
      const mant = trimmed.length > 1 ? `${trimmed[0]}.${trimmed.slice(1)}` : trimmed;
      return `${mant}e${exp >= 0 ? `+${exp}` : exp}`;
    }
    if (dot <= 0) return `0.${'0'.repeat(-dot)}${trimmed}`;
    if (dot >= trimmed.length) return `${trimmed}${'0'.repeat(dot - trimmed.length)}`;
    return `${trimmed.slice(0, dot)}.${trimmed.slice(dot)}`;
  }

  const DOUBLE_BUF = new ArrayBuffer(8);
  const DOUBLE_VIEW = new DataView(DOUBLE_BUF);

  function roundDoubleExactBigInt(abs, places) {
    if (abs === 0) return { digits: '0', dot: 1 };
    DOUBLE_VIEW.setFloat64(0, abs, false);
    const hi = DOUBLE_VIEW.getUint32(0, false);
    const lo = DOUBLE_VIEW.getUint32(4, false);
    const expBits = (hi >>> 20) & 0x7ff;
    const mant = (BigInt(hi & 0xfffff) << 32n) | BigInt(lo);
    const m = expBits === 0 ? mant : mant | (1n << 52n);
    const e = expBits === 0 ? -1074 : expBits - 1075;
    const shift = e + places;
    const numScaled = m * 5n ** BigInt(places);
    let q;
    if (shift >= 0) {
      q = numScaled << BigInt(shift);
    } else {
      const den = 1n << BigInt(-shift);
      q = numScaled / den;
      const twiceR = (numScaled % den) << 1n;
      if (twiceR > den || (twiceR === den && (q & 1n) === 1n)) q += 1n;
    }
    if (q === 0n) return { digits: '0', dot: 1 };
    const s = q.toString();
    return { digits: s, dot: s.length - places };
  }

  const FORMAT_NUMBER_KEYS = ['digits', 'percent'];
  function format_number(value, options) {
    let digits = null;
    let percent = false;
    if (given(options)) {
      if (!isObject(options)) {
        const id = 'format_number|options';
        if (!noted.has(id)) {
          noted.add(id);
          console.warn(`Hovercraft: format_number options must be an object, got ${kindOf(options)}.`);
        }
      } else {
        for (const [key, val] of Object.entries(options)) {
          if (!FORMAT_NUMBER_KEYS.includes(key)) {
            const id = `format_number|${key}`;
            if (!noted.has(id)) {
              noted.add(id);
              console.warn(
                `Hovercraft: format_number does not take ${quoted(key)}; it takes ${oneOf(FORMAT_NUMBER_KEYS)}${didYouMean(key, FORMAT_NUMBER_KEYS)}`,
              );
            }
          } else if (key === 'digits' && given(val)) {
            if (Number.isInteger(val) && val >= 0 && val <= 100) digits = val;
            else {
              const id = `format_number|digits|${String(val)}`;
              if (!noted.has(id)) {
                noted.add(id);
                const got = quoted(val);
                console.warn(`Hovercraft: format_number "digits" must be an integer from 0 to 100, got ${got}.`);
              }
            }
          } else if (key === 'percent' && given(val)) {
            if (typeof val === 'boolean') percent = val;
            else {
              const id = `format_number|percent|${String(val)}`;
              if (!noted.has(id)) {
                noted.add(id);
                console.warn(`Hovercraft: format_number "percent" must be true or false, got ${quoted(val)}.`);
              }
            }
          }
        }
      }
    }
    if (typeof value !== 'number' || !Number.isFinite(value)) return '';
    const neg = value < 0;
    const abs = Math.abs(value);
    let rounded;
    if (digits === null) {
      rounded = decimalParts(Number(abs.toPrecision(15)));
    } else {
      const places = digits + (percent ? 2 : 0);
      if (abs < 1e21 && places <= 40) {
        const exact = decimalParts(abs.toFixed(100));
        rounded = roundDecimalEven(exact.digits, exact.dot, places);
      } else {
        rounded = roundDoubleExactBigInt(abs, places);
      }
    }
    const shiftedDot = rounded.digits === '0' ? 1 : rounded.dot + (percent ? 2 : 0);
    const body = formatDecimalParts(rounded.digits, shiftedDot, digits);
    const isZero = /^0(?:\.0+)?$/.test(body);
    return `${neg && !isZero ? '-' : ''}${body}${percent ? '%' : ''}`;
  }
  const MD_ESCAPABLE = '!"#$%&\'()*+,-./:;<=>?@[\\]^_`{|}~';
  const MD_LINK_PREFIXES = ['http://', 'https://', 'mailto:'];
  const MD_LINK_BLANK = ['http://', 'https://'];
  const MD_LINK_SCHEMES = ['http', 'https', 'mailto'];
  const MD_LINK_REL = 'noopener noreferrer';
  const MD_NOTE_EXCLUDED = ' \t\\`*[]^';
  const MD_NOTE_ATTRIBUTE = 'data-hc-note';
  const MD_BULLET = /^[-*+] /;
  const MD_ORDERED = /^([0-9]{1,9})\. /;
  const MD_PICKABLE =
    'button, [role="button"], [role="option"], [role="tab"], [role="menuitem"], [role="tooltip"], .hc-item';
  const mdSpace = (c) => c === ' ' || c === '\t';
  const mdTrim = (t) => t.replace(/^[ \t]+|[ \t]+$/g, '');
  const mdLower = (t) => t.replace(/[A-Z]/g, (c) => String.fromCharCode(c.charCodeAt(0) + 32));
  const mdStarts = (t, prefixes) => prefixes.some((p) => mdLower(t).startsWith(p));

  function mdBlocks(text) {
    const out = [];
    let para = null;
    let items = null;
    let blank = false;
    const endPara = () => {
      if (para) out.push(['p', para.join(' ')]);
      para = null;
    };
    const endList = () => {
      if (items) out.push([items[0], items[1], items[2].map((i) => i.join(' '))]);
      items = null;
    };
    for (const line of text.split(/\r\n|\r|\n/)) {
      if (!mdTrim(line)) {
        endPara();
        blank = true;
        continue;
      }
      const bullet = MD_BULLET.exec(line);
      const ordered = bullet ? null : MD_ORDERED.exec(line);
      if (bullet || ordered) {
        endPara();
        const kind = bullet ? 'ul' : 'ol';
        if (items && items[0] !== kind) endList();
        if (!items) items = [kind, ordered ? Number(ordered[1]) : 1, []];
        const words = mdTrim(line.slice((bullet ?? ordered)[0].length));
        items[2].push(words ? [words] : []);
      } else if (items && !blank) items[2][items[2].length - 1].push(mdTrim(line));
      else {
        endList();
        para = [...(para ?? []), mdTrim(line)];
      }
      blank = false;
    }
    endPara();
    endList();
    return out;
  }

  function mdEscaped(s) {
    const out = new Array(s.length).fill(false);
    for (let i = 0; i < s.length; ) {
      if (s[i] === '\\' && i + 1 < s.length && MD_ESCAPABLE.includes(s[i + 1])) {
        out[i + 1] = true;
        i += 2;
      } else i += 1;
    }
    return out;
  }

  function mdNext(s, escaped, char, inCode) {
    const next = new Array(s.length + 1).fill(-1);
    for (let i = s.length - 1; i >= 0; i -= 1) next[i] = s[i] === char && !escaped[i] && !inCode[i] ? i : next[i + 1];
    return next;
  }

  function mdRuns(s) {
    const runs = new Map();
    for (let i = 0; i < s.length; ) {
      if (s[i] !== '`') {
        i += 1;
        continue;
      }
      let j = i;
      while (j < s.length && s[j] === '`') j += 1;
      if (!runs.has(j - i)) runs.set(j - i, []);
      runs.get(j - i).push(i);
      i = j;
    }
    return runs;
  }

  function mdCodeMask(s, runs) {
    const inCode = new Array(s.length).fill(false);
    const pointer = new Map();
    for (let i = 0; i < s.length; ) {
      if (s[i] === '\\' && i + 1 < s.length && MD_ESCAPABLE.includes(s[i + 1])) i += 2;
      else if (s[i] === '`') {
        let j = i;
        while (j < s.length && s[j] === '`') j += 1;
        const starts = runs.get(j - i) ?? [];
        let p = pointer.get(j - i) ?? 0;
        while (p < starts.length && starts[p] < j) p += 1;
        pointer.set(j - i, p);
        if (p < starts.length) {
          const end = starts[p] + (j - i);
          inCode.fill(true, i, end);
          i = end;
        } else i = j;
      } else i += 1;
    }
    return inCode;
  }

  const mdCode = (raw) =>
    raw.length >= 2 && raw[0] === ' ' && raw.at(-1) === ' ' && /[^ ]/.test(raw) ? raw.slice(1, -1) : raw;

  function mdUnescape(raw) {
    let out = '';
    for (let i = 0; i < raw.length; ) {
      if (raw[i] === '\\' && i + 1 < raw.length && MD_ESCAPABLE.includes(raw[i + 1])) {
        out += raw[i + 1];
        i += 2;
      } else out += raw[i++];
    }
    return out;
  }

  function mdNoteEnd(s, i) {
    if (s[i + 1] !== '^') return -1;
    let j = i + 2;
    while (j < s.length && !MD_NOTE_EXCLUDED.includes(s[j])) j += 1;
    return j > i + 2 && s[j] === ']' ? j : -1;
  }

  function mdInline(s, links = true, notes = true) {
    const tokens = [];
    let buf = '';
    const escaped = mdEscaped(s);
    const runs = mdRuns(s);
    const inCode = links ? mdCodeMask(s, runs) : null;
    const closeBracket = links ? mdNext(s, escaped, ']', inCode) : null;
    const closeParen = links ? mdNext(s, escaped, ')', inCode) : null;
    const pointer = new Map();
    const flush = () => {
      if (buf) tokens.push(['text', buf]);
      buf = '';
    };
    const linkAt = (i) => {
      const j = closeBracket[i + 1];
      if (j === -1 || j + 1 >= s.length || s[j + 1] !== '(') return null;
      const k = closeParen[j + 2];
      if (k === -1) return null;
      const raw = s.slice(j + 2, k);
      return raw && !/[ \t]/.test(raw) ? [j, k] : null;
    };
    const n = s.length;
    for (let i = 0; i < n; ) {
      const c = s[i];
      if (c === '\\' && i + 1 < n && MD_ESCAPABLE.includes(s[i + 1])) {
        buf += s[i + 1];
        i += 2;
      } else if (c === '`') {
        let j = i;
        while (j < n && s[j] === '`') j += 1;
        const starts = runs.get(j - i) ?? [];
        let p = pointer.get(j - i) ?? 0;
        while (p < starts.length && starts[p] < j) p += 1;
        pointer.set(j - i, p);
        if (p < starts.length) {
          flush();
          tokens.push(['code', mdCode(s.slice(j, starts[p]))]);
          i = starts[p] + (j - i);
        } else {
          buf += s.slice(i, j);
          i = j;
        }
      } else if (c === '[' && links && notes && mdNoteEnd(s, i) !== -1) {
        const end = mdNoteEnd(s, i);
        flush();
        tokens.push(['note', s.slice(i + 2, end)]);
        i = end + 1;
      } else if (c === '[' && links && !(i > 0 && s[i - 1] === '!' && !escaped[i - 1]) && linkAt(i)) {
        const [j, k] = linkAt(i);
        const raw = s.slice(j + 2, k);
        flush();
        tokens.push(['link', mdUnescape(raw), mdInline(s.slice(i + 1, j), false), mdStarts(raw, MD_LINK_PREFIXES)]);
        i = k + 1;
      } else if (c === '*') {
        let j = i;
        while (j < n && s[j] === '*') j += 1;
        if (j - i > 3) buf += s.slice(i, j);
        else {
          flush();
          tokens.push({ count: j - i, canOpen: j < n && !mdSpace(s[j]), canClose: i > 0 && !mdSpace(s[i - 1]) });
        }
        i = j;
      } else {
        buf += c;
        i += 1;
      }
    }
    flush();
    return mdEmphasis(tokens);
  }

  function mdJoin(pieces) {
    const joined = [];
    for (const p of pieces) {
      if (p[0] === 'text' && joined.at(-1)?.[0] === 'text')
        joined[joined.length - 1] = ['text', joined.at(-1)[1] + p[1]];
      else if (p[0] !== 'text' || p[1]) joined.push(p);
    }
    return joined;
  }

  function mdEmphasis(tokens) {
    const stack = [];
    const tops = { em: [], strong: [] };
    const close = (kind) => {
      const pos = tops[kind].at(-1);
      for (const mark of stack.slice(pos + 1)) {
        mark[1] = 'text';
        tops[mark[0]].pop();
      }
      stack.length = pos + 1;
      stack.pop()[1] = 'closed';
      tops[kind].pop();
    };
    for (const tok of tokens) {
      if (Array.isArray(tok)) continue;
      const closed = [];
      if (tok.canClose) {
        const wants =
          tok.count === 3
            ? ['em', 'strong'].filter((k) => tops[k].length).sort((a, b) => tops[b].at(-1) - tops[a].at(-1))
            : [tok.count === 1 ? 'em' : 'strong'];
        for (const kind of wants) {
          if (tops[kind].length) {
            close(kind);
            closed.push(kind);
          }
        }
      }
      if (closed.length) {
        const used = closed.reduce((sum, k) => sum + (k === 'strong' ? 2 : 1), 0);
        tok.pieces = [
          ...closed.map((k) => ['close', k]),
          ...(tok.count > used ? [['text', '*'.repeat(tok.count - used)]] : []),
        ];
      } else if (tok.canOpen) {
        tok.opened = { 1: ['em'], 2: ['strong'], 3: ['em', 'strong'] }[tok.count].map((kind) => {
          const mark = [kind, 'open'];
          stack.push(mark);
          tops[kind].push(stack.length - 1);
          return mark;
        });
      } else tok.pieces = [['text', '*'.repeat(tok.count)]];
    }
    for (const mark of stack) mark[1] = 'text';
    const out = [];
    for (const tok of tokens) {
      if (Array.isArray(tok)) out.push(tok);
      else if (tok.opened)
        for (const [kind, state] of tok.opened)
          out.push(state === 'closed' ? ['open', kind] : ['text', kind === 'strong' ? '**' : '*']);
      else out.push(...tok.pieces);
    }
    return mdJoin(out);
  }

  const mdPlain = (pieces) =>
    pieces.map((p) => (p[0] === 'text' || p[0] === 'code' ? p[1] : p[0] === 'link' ? mdPlain(p[2]) : '')).join('');

  function mdLink(href, at) {
    const a = document.createElement('a');
    a.setAttribute('href', href);
    a.setAttribute('rel', MD_LINK_REL);
    if (mdStarts(href, MD_LINK_BLANK)) a.setAttribute('target', '_blank');
    a.addEventListener('click', (e) => {
      e.stopPropagation();
      const root = a.closest('[data-hc-visual]');
      const detail = stamp(
        {
          href,
          by: 'reader',
          field: at.field,
          id: at.id,
          part: root?.dataset.hcVisual ?? null,
          name: root?.dataset.hcName ?? null,
        },
        a.ownerDocument,
      );
      (root ?? a).dispatchEvent(new CustomEvent('hc:link', { bubbles: true, detail }));
    });
    return a;
  }

  function mdScheme(href, words, at) {
    const found = /^([a-z][a-z0-9]*):/.exec(mdLower(href));
    if (!found || MD_LINK_SCHEMES.includes(found[1])) return null;
    if (!at.schemes || !Object.hasOwn(at.schemes, found[1]) || typeof at.schemes[found[1]] !== 'function') return null;
    try {
      const node = at.schemes[found[1]]({
        href,
        rest: href.slice(found[1].length + 1),
        words,
        field: at.field,
        id: at.id,
      });
      return node instanceof Node ? node : null;
    } catch {
      return null;
    }
  }

  function mdNodes(pieces, at) {
    const out = [];
    const open = [];
    const into = () => open.at(-1) ?? null;
    const add = (node) => (into() ? into().append(node) : out.push(node));
    for (const p of pieces) {
      if (p[0] === 'text') add(document.createTextNode(p[1]));
      else if (p[0] === 'code') add(Object.assign(document.createElement('code'), { textContent: p[1] }));
      else if (p[0] === 'open') {
        const el = document.createElement(p[1]);
        add(el);
        open.push(el);
      } else if (p[0] === 'close') open.pop();
      else if (p[0] === 'note') {
        const span = document.createElement('span');
        span.setAttribute(MD_NOTE_ATTRIBUTE, p[1]);
        span.textContent = `[^${p[1]}]`;
        add(span);
      } else if (p[3] && !at.words) {
        const a = mdLink(p[1], at);
        a.append(...mdNodes(p[2], at));
        add(a);
      } else {
        const words = mdNodes(p[2], at);
        const drawn = p[3] || at.words ? null : mdScheme(p[1], words, at);
        for (const node of drawn ? [drawn] : words) add(node);
      }
    }
    return out;
  }

  function markdown(el, text, { inline = false, field = null, id = null, notes = true, schemes = null } = {}) {
    const at = {
      field: field ?? null,
      id: id === null || id === undefined ? null : String(id),
      words: Boolean(el.closest?.(MD_PICKABLE)),
      schemes: schemes !== null && typeof schemes === 'object' ? schemes : null,
    };
    const read = notes !== false;
    el.classList.toggle('hc-md', !inline);
    el.classList.toggle('hc-md-inline', !!inline);
    if (text === null || text === undefined) {
      el.replaceChildren();
      return el;
    }
    const parts = mdBlocks(String(text));
    if (inline) {
      const pieces = [];
      for (const b of parts) {
        const marker = (i) => (b[0] === 'ul' ? '-' : `${b[1] + i}.`);
        const lines = b[0] === 'p' ? [b[1]] : b[2].map((item, i) => `${marker(i)} ${item}`.replace(/ +$/, ''));
        for (const line of lines) {
          if (pieces.length) pieces.push(['text', ' ']);
          for (const piece of mdInline(line, true, read)) pieces.push(piece);
        }
      }
      el.replaceChildren(...mdNodes(mdJoin(pieces), at));
      return el;
    }
    const nodes = parts.map((b) => {
      if (b[0] === 'p') {
        const p = document.createElement('p');
        p.append(...mdNodes(mdInline(b[1], true, read), at));
        return p;
      }
      const list = document.createElement(b[0]);
      if (b[0] === 'ol' && b[1] !== 1) list.setAttribute('start', String(b[1]));
      for (const item of b[2]) {
        const li = document.createElement('li');
        li.append(...mdNodes(mdInline(item, true, read), at));
        list.append(li);
      }
      return list;
    });
    el.replaceChildren(...nodes);
    return el;
  }

  const MD_MARKS = ['\\', '`', '*', '[', ']'];
  markdown.escape = (text) => {
    if (text === null || text === undefined) return '';
    let out = String(text).replace(/\s*[\r\n]\s*/g, ' ');
    out = Array.from(out, (c) => (MD_MARKS.includes(c) ? `\\${c}` : c)).join('');
    const ordered = MD_ORDERED.exec(out);
    if (ordered) return `${ordered[1]}\\${out.slice(ordered[1].length)}`;
    return MD_BULLET.test(out) ? `\\${out}` : out;
  };

  markdown.plain = (text, { notes = true } = {}) => {
    if (text === null || text === undefined) return '';
    const words = [];
    for (const b of mdBlocks(String(text))) {
      if (b[0] === 'p') words.push(mdPlain(mdInline(b[1], true, notes !== false)));
      else for (const item of b[2]) words.push(mdPlain(mdInline(item, true, notes !== false)));
    }
    return words.join(' ');
  };
  Object.freeze(markdown);
  const TIP_NAMES = Object.freeze({
    attr: 'data-hc-tip',
    attrPrefix: 'data-hc',
    css: 'hc-tip',
    who: 'Hovercraft',
    standalone: true,
    skip: '',
  });

  function createTipEngine(env) {
    const NAMES = TIP_NAMES;
    const ATTR_PREFIX = NAMES.attrPrefix ?? NAMES.attr;
    const CSS = NAMES.css;
    const PRIV = '--hc-i-tip';
    const HINT_DELAY = 300;
    const JOINS = ['arrow', 'none', 'line', 'leader', 'curve'];
    const SHAPES = ['card', 'cut', 'pill', 'block', 'edge'];
    const JOIN_ANCHORS = ['center', 'start', 'end', 'auto'];
    const SHAPE_PARTS = {
      card: { out: 0, narrow: {}, fall: { overlay: ['arrow'] }, marks: [], plain_on: [] },
      cut: { out: 0, narrow: {}, fall: { overlay: ['arrow'] }, marks: ['cut'], plain_on: ['sheet', 'in'] },
      pill: {
        out: 0,
        narrow: {},
        fall: { overlay: ['arrow'], box: ['line', 'none'] },
        marks: [],
        plain_on: ['sheet', 'in'],
      },
      block: { out: 0, narrow: {}, fall: { overlay: ['arrow'] }, marks: [], plain_on: ['sheet', 'in'] },
      edge: {
        out: 5,
        narrow: { box: 'none' },
        fall: { overlay: ['none'] },
        marks: ['face'],
        plain_on: ['sheet', 'in'],
      },
    };
    const JOIN_PARTS = {
      arrow: { drawn_by: 'box', room: 5, least_gap: 0 },
      none: { drawn_by: 'gap', room: 0, least_gap: 0 },
      line: { drawn_by: 'overlay', room: 18, least_gap: 12 },
      leader: { drawn_by: 'overlay', room: 18, least_gap: 12 },
      curve: { drawn_by: 'overlay', room: 18, least_gap: 12 },
    };
    const OVERLAY_JOINS = ['line', 'leader', 'curve'];
    const MOTION_WORDS = {
      enter: ['fade', 'slide', 'rise', 'scale', 'pop', 'none'],
      exit: ['mirror', 'fade', 'none'],
      speed: ['fast', 'normal', 'slow'],
      move: ['jump', 'glide'],
    };
    const DEFAULT_MOTION = Object.freeze({ enter: 'fade', exit: 'mirror', speed: 'normal', move: 'jump' });
    const MOTION_ENTER = {
      fade: { ms: 120, tier: 's', ease: 'out', travel: 0, scale: 1 },
      slide: { ms: 120, tier: 's', ease: 'out', travel: 4, scale: 1 },
      rise: { ms: 160, tier: 'm', ease: 'emphasized', travel: 10, scale: 1 },
      scale: { ms: 140, tier: 's', ease: 'emphasized', travel: 0, scale: 0.95 },
      pop: { ms: 240, tier: 'l', ease: 'spring', travel: 6, scale: 0.88 },
    };
    const MOTION_EXIT = {
      fade: { ms: 90, tier: 's', ease: 'out' },
      mirror: { follows_enter: true, ratio: 0.7 },
    };
    const MOTION_MOVE = {
      glide: { ms: 170, tier: 'm', ease: 'emphasized', grace: 300 },
    };
    const MOTION_GROW = { ms: 200, tier: 'm', ease: 'emphasized' };
    const MOTION_REDUCED = { ms: 80, ease: 'linear' };
    const MOTION_CURVES = {
      out: 'cubic-bezier(0, 0, 0.2, 1)',
      emphasized: 'cubic-bezier(0.2, 0, 0, 1)',
      spring: 'cubic-bezier(0.34, 1.56, 0.64, 1)',
    };
    const MOTION_REST = {
      opacity: 1,
      travel: 0,
      scale: 1,
      scale_along: 1,
      scale_across: 1,
      turn: 0,
      fold: 0,
      reveal: 1,
      blur: 0,
    };
    const MOTION_PERSPECTIVE = 600;
    const MOTION_ORIGINS = ['near', 'centre', 'corner'];
    const MOTION_SPEEDS = { fast: 0.6, normal: 1, slow: 1.8 };
    const PIN_LIMIT = { min: 1, max: 10, default: 1 };
    const PLACEMENTS = ['auto', 'top', 'bottom', 'left', 'right'];
    const ANCHORS = ['item', 'content'];
    const MORE_ON = ['pin', 'hover'];
    const MORE_CUE = ['icon', 'none'];
    const BUTTON_SHAPES = ['square', 'round'];
    const MOTION_CSS = ['fade', 'slide', 'none'];
    const SETTINGS = {
      join_size: {
        set: 'join-size',
        type: 'number',
        min: 1,
        max: 12,
        whole: false,
        outOfRange: 'default',
        dependsOn: 'join',
        by: {
          arrow: { min: 8, max: 12, whole: true, size: 8 },
          line: { min: 1, max: 4, whole: false, size: 1.25 },
          leader: { min: 1, max: 4, whole: false, size: 1.25 },
          curve: { min: 1, max: 4, whole: false, size: 1.25 },
        },
        notes: { misfit: 'a {kind} join', unsized: 'the join is {kind}' },
        say: 'a number or Npx: 8 to 12 (whole) for an arrow, 1 to 4 for a line, leader or curve',
      },
      join_anchor: { set: 'join-anchor', type: 'word', values: JOIN_ANCHORS, say: 'one of center, start, end, auto' },
      gap: {
        set: 'gap',
        type: 'number',
        min: 0,
        max: 24,
        whole: false,
        outOfRange: 'clamp',
        grammar: 'css_length',
        say: 'a number of px, bare or Npx',
      },
      buttons_offset: {
        set: 'buttons-offset',
        type: 'number',
        min: -16,
        max: 8,
        whole: true,
        outOfRange: 'refuse',
        say: 'a whole number of px from -16 to 8',
      },
      buttons_chip: { set: 'buttons-chip', type: 'flag', say: '1 or 0' },
      buttons_shape: { set: 'buttons-shape', type: 'word', values: BUTTON_SHAPES, say: 'square or round' },
      shape: { set: 'shape', type: 'word', values: SHAPES, say: 'one of card, cut, pill, block, edge' },
      shape_size: {
        set: 'shape-size',
        type: 'number',
        min: 0,
        max: 24,
        whole: false,
        outOfRange: 'default',
        dependsOn: 'shape',
        by: {
          block: { min: 0, max: 12, size: 4 },
          cut: { min: 4, max: 24, size: 12 },
          edge: { min: 2, max: 12, size: 4 },
          pill: { min: 0, max: 24, size: 12 },
        },
        notes: { misfit: 'a {kind}', unsized: 'a {kind} has no size' },
        say: 'a number or Npx: 0 to 12 for a block, 4 to 24 for a cut, 2 to 12 for an edge, 0 to 24 for a pill',
      },
    };
    const PRESET_TEXT = {
      bubble:
        '{"radius":16,"line_width":1.5,"font":"ui-rounded, \\"Hiragino Maru Gothic ProN\\", system-ui, sans-serif","size":1,"delay":300,"space":14,"space_x":22,"join":"arrow","join_anchor":"start","shape":"card","motion":{"enter":"pop"},"buttons_offset":-12,"buttons_chip":true,"buttons_shape":"round","icons":{"close":"<svg viewBox=\\"0 0 24 24\\" fill=\\"none\\" stroke=\\"currentColor\\" stroke-width=\\"2\\" stroke-linecap=\\"round\\" stroke-linejoin=\\"round\\"><path d=\\"M18 6 6 18\\"/><path d=\\"m6 6 12 12\\"/></svg>"},"light":{"bg":"#E6F7F4","ink":"#12332F","line":"#50998E","shadow":"0 8px 20px -6px rgba(15, 118, 110, 0.28)","muted":"#3D625D","link":"#0F766E","accent":"#0F766E","focus":"#0F766E"},"dark":{"bg":"#15302D","ink":"#D9F5F0","line":"#3F8F84","shadow":"0 8px 20px -6px rgba(15, 118, 110, 0.28)","muted":"#A5CFC8","link":"#5EEAD4","accent":"#5EEAD4","focus":"#5EEAD4"},"blocks":{"title":{"size":"1.04em","weight":700,"lineheight":1.4},"text":{"lineheight":1.4},"label":{"size":12,"weight":600,"lineheight":1.4},"value":{"size":12,"lineheight":1.4},"code":{"radius":10},"more":{"radius":16}}}',
      contrast:
        '{"radius":3,"line_width":2,"focus_width":3,"font":"ui-sans-serif, system-ui, sans-serif","size":1,"delay":300,"space":8,"join":"arrow","motion":{"enter":"fade"},"buttons_shape":"square","light":{"bg":"#FFFFFF","ink":"#000000","line":"#000000","shadow":"none","muted":"#2B2B2B","link":"#0033CC","accent":"#0033CC","focus":"#0033CC","join_colour":"#000000"},"dark":{"bg":"#000000","ink":"#FFFFFF","line":"#FFFFFF","shadow":"none","muted":"#E3E3E3","link":"#FFE14D","accent":"#FFE14D","focus":"#FFE14D","join_colour":"#FFFFFF"},"blocks":{"kicker":{"size":12,"weight":700,"case":"uppercase","tracking":0.05},"title":{"size":"1.08em","weight":800},"meta":{"size":12},"text":{"lineheight":1.45},"badge":{"radius":2,"size":12,"weight":700},"label":{"size":12,"weight":700,"tracking":0.02,"light":{"ink":"#000000"},"dark":{"ink":"#FFFFFF"}},"value":{"weight":600},"code":{"radius":2,"size":12},"buttons":{"radius":2},"more":{"radius":2}}}',
      dense:
        '{"radius":3,"font":"ui-sans-serif, system-ui, -apple-system, \\"Segoe UI\\", sans-serif","size":0.95,"delay":350,"space":5,"join":"none","motion":{"enter":"fade","speed":"fast"},"light":{"bg":"#FBFAF4","ink":"#141A20","line":"#1C2530","code_bg":"#E6F4F1","shadow":"0 1px 0 rgba(20, 26, 32, 0.08), 0 6px 14px -6px rgba(20, 26, 32, 0.45)"},"dark":{"bg":"#1A2129","ink":"#E8EDF2","line":"#6C7E90","code_bg":"#12302C","shadow":"0 1px 0 rgba(0, 0, 0, 0.4), 0 8px 16px -6px rgba(0, 0, 0, 0.8)"},"blocks":{"kicker":{"size":"0.78em","weight":700,"case":"uppercase","tracking":0.06,"light":{"ink":"#0F766E"},"dark":{"ink":"#5EEAD4"}},"title":{"size":"1em","weight":700},"meta":{"font":"ui-monospace, Menlo, monospace","size":"0.85em"},"text":{"size":"0.95em"},"label":{"size":12,"weight":700,"case":"uppercase","tracking":0.06,"light":{"ink":"#0F766E"},"dark":{"ink":"#5EEAD4"}},"value":{"font":"ui-monospace, Menlo, monospace","size":"0.95em","weight":600},"badge":{"radius":2,"size":"0.78em","weight":700,"case":"uppercase","tracking":0.06,"light":{"ink":"#0F766E"},"dark":{"ink":"#5EEAD4"}},"code":{"size":12,"radius":2},"output":{"pad":4,"radius":2},"buttons":{"radius":2}}}',
      editorial:
        '{"radius":2,"font":"Charter, \\"Iowan Old Style\\", Georgia, serif","size":1.15,"delay":300,"space":12,"join":"line","motion":{"enter":"fade","speed":"slow"},"light":{"bg":"#FBF8F3","ink":"#2B2622","line":"#8A7F6C","code_bg":"#F1EBE1","shadow":"none","muted":"#7A6F64","link":"#8A3B12"},"dark":{"bg":"#24211D","ink":"#ECE6DC","line":"#8A806B","code_bg":"#2F2B25","shadow":"none","muted":"#A89D90","link":"#E0A47A"},"blocks":{"heading":{"bleed":false},"kicker":{"size":"0.72em","case":"uppercase","tracking":0.12},"title":{"size":"1.45em","weight":400},"meta":{"size":"0.9em"},"text":{"size":"1.05em","lineheight":1.55},"label":{"style":"italic"},"badge":{"radius":2,"size":"0.85em","light":{"bg":"#EFE6D8"},"dark":{"bg":"#3A342C"}},"code":{"radius":0},"output":{"pad":8}}}',
      hud: '{"radius":0,"line_width":1.5,"font":"ui-monospace, \\"SF Mono\\", Menlo, Consolas, monospace","size":0.96,"delay":300,"space":9,"space_x":15,"gap":0,"join":"leader","join_anchor":"start","shape":"cut","motion":{"enter":"slide","speed":"fast"},"buttons_offset":3,"buttons_chip":true,"buttons_shape":"square","icons":{"close":"<svg viewBox=\\"0 0 24 24\\" fill=\\"none\\" stroke=\\"currentColor\\" stroke-width=\\"2\\" stroke-linecap=\\"round\\" stroke-linejoin=\\"round\\"><path d=\\"M18 6 6 18\\"/><path d=\\"m6 6 12 12\\"/></svg>"},"light":{"bg":"#EDF5FA","ink":"#092234","line":"#5893B8","shadow":"0 4px 8px rgba(9, 34, 52, 0.14)","muted":"#335973","link":"#005F99","accent":"#005F99","focus":"#005F99","join_colour":"#005F99"},"dark":{"bg":"#09141F","ink":"#DCF4FF","line":"#336789","shadow":"0 4px 8px rgba(0, 0, 0, 0.5)","muted":"#82B3CC","link":"#38BDF8","accent":"#38BDF8","focus":"#38BDF8","join_colour":"#38BDF8"},"blocks":{"kicker":{"font":"ui-monospace, \\"SF Mono\\", Menlo, Consolas, monospace","size":"0.72em","case":"uppercase"},"title":{"size":"1.04em","weight":700,"lineheight":1.4},"text":{"lineheight":1.4},"label":{"size":12,"weight":600,"lineheight":1.4},"value":{"size":12,"lineheight":1.4},"code":{"radius":0},"buttons":{"radius":0},"more":{"radius":0}}}',
      lively:
        '{"radius":12,"font":"ui-rounded, \\"Hiragino Maru Gothic ProN\\", Nunito, system-ui, sans-serif","size":1.05,"delay":300,"space":6,"join":"curve","motion":{"enter":"pop"},"buttons_offset":3,"buttons_chip":true,"buttons_shape":"round","light":{"bg":"#FFFFFF","ink":"#1B2234","line":"#8493B8","shadow":"0 14px 30px -10px rgba(27, 34, 52, 0.18), 0 4px 10px -3px rgba(27, 34, 52, 0.09)","muted":"#4E5B78","link":"#6D28D9","accent":"#6D28D9","focus":"#6D28D9"},"dark":{"bg":"#222940","ink":"#F4F6FC","line":"#6B7DB3","shadow":"0 18px 36px -8px rgba(5, 8, 18, 0.62), 0 4px 12px -2px rgba(5, 8, 18, 0.45)","muted":"#B4C0DE","link":"#C4B5FD","accent":"#C4B5FD","focus":"#C4B5FD"},"blocks":{"heading":{"bleed":true,"pad":8,"light":{"bg":"#6D28D9","ink":"#FFFFFF"},"dark":{"bg":"#5B21B6","ink":"#FFFFFF"}},"kicker":{"size":"0.85em","weight":700,"case":"uppercase","tracking":0.08,"light":{"ink":"#EDE9FE"},"dark":{"ink":"#EDE9FE"}},"title":{"size":"1.2em","weight":800},"meta":{"size":"0.85em","light":{"ink":"#EDE9FE"},"dark":{"ink":"#EDE9FE"}},"text":{"lineheight":1.45},"badge":{"radius":16,"size":"0.88em","weight":700,"case":"uppercase","tracking":0.05,"light":{"bg":"#FEF3C7","ink":"#92400E","line":"#B45309"},"dark":{"bg":"#FDE047","ink":"#1B2234","line":"#FACC15"}},"label":{"weight":700,"light":{"ink":"#6D28D9"},"dark":{"ink":"#C4B5FD"}},"value":{"weight":600},"code":{"radius":10},"buttons":{"weight":700}}}',
      modern:
        '{"radius":8,"font":"ui-sans-serif, system-ui, -apple-system, \\"Segoe UI\\", Roboto, sans-serif","size":1,"delay":300,"space":10,"join":"arrow","motion":{"enter":"rise"},"buttons_offset":-12,"buttons_chip":true,"buttons_shape":"round","light":{"bg":"#FFFFFF","ink":"#14171F","line":"#8A92A3","shadow":"0 1px 2px rgba(15, 20, 30, 0.05), 0 8px 24px -6px rgba(15, 20, 30, 0.1)","muted":"#525B6C","link":"#1D4ED8","accent":"#1D4ED8","focus":"#1D4ED8"},"dark":{"bg":"#171A22","ink":"#EEF1F6","line":"#6F7A90","shadow":"0 2px 6px rgba(0, 0, 0, 0.35), 0 12px 28px -6px rgba(0, 0, 0, 0.55)","muted":"#9AA3B5","link":"#60A5FA","accent":"#60A5FA","focus":"#60A5FA"},"blocks":{"heading":{"bleed":true,"pad":8,"light":{"bg":"#1D4ED8","ink":"#FFFFFF"},"dark":{"bg":"#1E40AF","ink":"#FFFFFF"}},"kicker":{"size":"0.85em","weight":600,"case":"uppercase","tracking":0.08,"light":{"ink":"#E0E7FF"},"dark":{"ink":"#E0E7FF"}},"title":{"size":"1.15em","weight":700},"meta":{"size":"0.9em","light":{"ink":"#DBEAFE"},"dark":{"ink":"#DBEAFE"}},"text":{"lineheight":1.45},"badge":{"radius":16,"size":"0.9em","weight":600,"light":{"bg":"#EFF6FF","ink":"#1D4ED8","line":"#3B82F6"},"dark":{"bg":"#1E293B","ink":"#93C5FD","line":"#60A5FA"}},"label":{"weight":600},"value":{"weight":500},"code":{"radius":6},"buttons":{"weight":600}}}',
      sober:
        '{"radius":2,"font":"ui-sans-serif, system-ui, sans-serif","size":1,"delay":300,"space":8,"join":"arrow","motion":{"enter":"fade"},"buttons_shape":"square","light":{"bg":"#FBFAF6","ink":"#1C2128","line":"#59626D","shadow":"2px 2px 0 rgba(28, 33, 40, 0.16)","muted":"#59626D","link":"#2C4A6E","accent":"#3D4652"},"dark":{"bg":"#181C21","ink":"#E8E5DD","line":"#7F8994","shadow":"2px 2px 0 rgba(0, 0, 0, 0.55)","muted":"#9DA5AF","link":"#8FB3D9","accent":"#B6BFC9"},"blocks":{"heading":{"bleed":false},"kicker":{"size":12,"weight":600,"tracking":0.04},"title":{"size":14,"weight":600},"meta":{"size":12},"text":{"lineheight":1.45},"badge":{"radius":2,"size":12,"weight":500,"light":{"bg":"#F1EFE9","ink":"#3D4652","line":"#59626D"},"dark":{"bg":"#22272E","ink":"#D0D6DC","line":"#7F8994"}},"label":{"size":12,"weight":500,"tracking":0.02},"value":{"weight":500},"code":{"radius":2,"size":12},"buttons":{"radius":2}}}',
      swiss:
        '{"radius":0,"font":"\\"Helvetica Neue\\", Arial, system-ui, sans-serif","size":1,"delay":300,"space":8,"space_x":11,"gap":0,"join":"line","join_size":2,"join_anchor":"start","shape":"block","motion":{"enter":"none"},"buttons_offset":3,"buttons_chip":false,"buttons_shape":"square","icons":{"close":"<svg viewBox=\\"0 0 24 24\\" fill=\\"none\\" stroke=\\"currentColor\\" stroke-width=\\"2\\" stroke-linecap=\\"round\\" stroke-linejoin=\\"round\\"><path d=\\"M18 6 6 18\\"/><path d=\\"m6 6 12 12\\"/></svg>"},"light":{"bg":"#FFFFFF","ink":"#111111","line":"#111111","muted":"#525252","link":"#C81E2B","accent":"#C81E2B","focus":"#C81E2B","join_colour":"#C81E2B","shape_colour":"#111111"},"dark":{"bg":"#161616","ink":"#F5F5F5","line":"#F5F5F5","muted":"#B0B0B0","link":"#FF6B74","accent":"#FF6B74","focus":"#FF6B74","join_colour":"#FF6B74","shape_colour":"#52525B"},"blocks":{"title":{"size":"1.04em","weight":800,"tracking":-0.01,"lineheight":1.4},"text":{"lineheight":1.4},"label":{"size":12,"weight":600,"lineheight":1.4},"value":{"size":12,"lineheight":1.4},"code":{"radius":0},"buttons":{"radius":0},"more":{"radius":0}}}',
      terminal:
        '{"radius":4,"font":"ui-monospace, \\"SF Mono\\", Menlo, Consolas, monospace","size":0.96,"delay":300,"space":7,"space_x":11,"gap":6,"join":"none","shape":"card","motion":{"enter":"slide","speed":"fast"},"buttons_offset":4,"buttons_chip":false,"buttons_shape":"square","icons":{"title":"<svg viewBox=\\"0 0 24 24\\" fill=\\"none\\" stroke=\\"currentColor\\" stroke-width=\\"2\\" stroke-linecap=\\"round\\" stroke-linejoin=\\"round\\"><path d=\\"m4 17 6-6-6-6\\"/><path d=\\"M12 19h8\\"/></svg>","close":"<svg viewBox=\\"0 0 24 24\\" fill=\\"none\\" stroke=\\"currentColor\\" stroke-width=\\"2\\" stroke-linecap=\\"round\\" stroke-linejoin=\\"round\\"><path d=\\"M18 6 6 18\\"/><path d=\\"m6 6 12 12\\"/></svg>"},"light":{"bg":"#FAFAF7","ink":"#1F2328","line":"#91918A","shadow":"0 6px 18px -4px rgba(0, 0, 0, 0.28)","muted":"#5C6370","link":"#6A3FC9","accent":"#6A3FC9","focus":"#6A3FC9"},"dark":{"bg":"#282A36","ink":"#F8F8F2","line":"#6F7287","shadow":"0 6px 18px -4px rgba(0, 0, 0, 0.28)","muted":"#A3ACD0","link":"#BD93F9","accent":"#BD93F9","focus":"#BD93F9"},"blocks":{"heading":{"bleed":true,"light":{"bg":"#ECEBE5","ink":"#1F2328","line":"#91918A"},"dark":{"bg":"#21222C","ink":"#F8F8F2","line":"#6F7287"}},"title":{"weight":600,"lineheight":1.4},"text":{"lineheight":1.4},"label":{"size":12,"weight":500,"case":"lowercase","lineheight":1.4},"value":{"size":12,"lineheight":1.4},"code":{"radius":3},"buttons":{"radius":3},"more":{"radius":3}}}',
    };
    const THEME_TEXT =
      '{"base":["bg","ink","line","font","font-size","radius","line-width","shadow","space","space-x","muted","link","accent","focus","join-colour","shape-colour","inset-shadow","focus-width"],"blocks":{"heading":["bg","ink","line","radius","pad","font","size","weight","style","case","tracking","lineheight","bleed"],"kicker":["ink","font","size","weight","style","case","tracking","lineheight"],"title":["ink","font","size","weight","style","case","tracking","lineheight"],"meta":["ink","font","size","weight","style","case","tracking","lineheight"],"text":["ink","font","size","weight","style","case","tracking","lineheight"],"badge":["bg","ink","line","radius","pad","font","size","weight","style","case","tracking","lineheight"],"label":["ink","font","size","weight","style","case","tracking","lineheight"],"value":["ink","font","size","weight","style","case","tracking","lineheight"],"code":["bg","ink","line","radius","pad","font","size","weight","style","case","tracking","lineheight"],"output":["bg","ink","line","radius","pad","font","size","weight","style","case","tracking","lineheight"],"foot":["ink","font","size","weight","style","case","tracking","lineheight"],"more":["bg","ink","line","radius","pad","font","size","weight","style","case","tracking","lineheight"],"buttons":["bg","ink","line","radius","pad","font","size","weight","style","case","tracking","lineheight"]},"colours":["bg","ink","line"],"bare":{"size":"px","font-size":"px","tracking":"em","radius":"px","line-width":"px","focus-width":"px","pad":"px","space":"px","space-x":"px"},"modes":["bg","ink","line","shadow","inset-shadow","muted","link","accent","focus","join-colour","shape-colour"]}';
    const THEME = JSON.parse(THEME_TEXT);
    const PHONE = 600;
    const LEAVE_MS = 100;
    const GAP = 6;
    const JOIN_DRAW_MS = 160;
    const CUT = 200;
    const DEFAULT_LABELS = Object.freeze({
      copy: 'Copy',
      copied: 'Copied',
      copy_failed: 'Copy failed',
      close: 'Close',
      pin: 'Pin',
      not_available: 'Not available:',
      pinned: '{label}: details pinned. Tab to reach them.',
      code_line: 'code: {first}',
      code_line_empty: 'code, 1 line',
      code_lines: 'code, {n} lines, starting {first}',
      code_lines_empty: 'code, {n} lines',
      more: 'More',
      more_pinned: 'More when pinned',
    });
    const formatLabel = (s, v) => String(s).replace(/\{(\w+)\}/g, (m, k) => (tipOwn(v, k) ? String(v[k]) : m));
    function labelsAt(from) {
      return merged(from, ({ mine }) => (mine?.labels ? [mine.labels] : []), DEFAULT_LABELS);
    }
    function iconsAt(from) {
      const pf = presetFrom(from);
      const set = pf ? presetData(pf.name)?.icons : null;
      return merged(
        from,
        ({ node, mine }) => {
          const parts = [];
          if (mine?.icons) parts.push(mine.icons);
          if (node === pf?.node && tipObject(set))
            parts.push(new Map(Object.keys(ICONS).flatMap((k) => (tipText(set[k]) ? [[k, set[k]]] : []))));
          return parts;
        },
        ICONS,
      );
    }
    const RESERVED = [
      'title',
      'text',
      'html',
      'badge',
      'fields',
      'code',
      'group',
      'host',
      'rows',
      'steps',
      'spark',
      'actions',
      'visual',
      'part',
      'widget',
      'compare',
      'need',
    ];
    const BLOCK_FLAGS = {
      region: { values: ['head', 'body'], default: 'body' },
      name_field: { type: 'string' },
      holds: { type: 'boolean' },
      keeps_node: { type: 'boolean' },
      slot: { type: 'boolean' },
      needs_pin: { type: 'list' },
      needs_pin_block: { type: 'boolean' },
      pressable: { values: ['always', 'by_content'] },
      elements: { type: 'list' },
      width: { values: ['auto', 'wide', 'fit'], default: 'auto' },
    };
    const NATIVE = {
      title: {
        shape: {
          text: { type: 'string', required: true },
          kicker: { type: 'string', required: false },
          meta: { type: 'string', required: false },
          parent: { type: 'string', required: false },
        },
        region: 'head',
        name_field: 'text',
        elements: ['heading', 'kicker', 'title', 'meta'],
      },
      text: {
        shape: {
          text: { type: 'string', required: true },
          size: { type: 'enum', required: false, values: ['small', 'large'] },
          parent: { type: 'string', required: false },
        },
        region: 'body',
        pressable: 'by_content',
        elements: ['text'],
      },
      html: {
        shape: {
          html: { type: 'string', required: true },
          as: {
            type: 'enum',
            required: false,
            values: ['text', 'title', 'badge'],
            default: 'text',
            tags: { text: 'div', title: 'div', badge: 'span' },
          },
          tone: { type: 'string', required: false },
          size: { type: 'enum', required: false, values: ['small', 'large'] },
          parent: { type: 'string', required: false },
        },
        region: 'body',
        pressable: 'by_content',
        elements: ['text', 'title', 'badge', 'heading'],
      },
      badge: {
        shape: {
          text: { type: 'string', required: true },
          tone: { type: 'string', required: false },
          parent: { type: 'string', required: false },
        },
        region: 'body',
        elements: ['badge'],
      },
      fields: {
        shape: {
          fields: {
            type: 'list',
            required: true,
            min: 1,
            fields: { label: { type: 'string', required: true }, value: { type: 'scalar', required: true } },
          },
          parent: { type: 'string', required: false },
        },
        region: 'body',
        elements: ['label', 'value'],
      },
      code: {
        shape: {
          field: { type: 'string', required: true },
          language: { type: 'string', required: false },
          copy: { type: 'boolean', required: false },
          parent: { type: 'string', required: false },
        },
        region: 'body',
        needs_pin: ['copy'],
        elements: ['code'],
      },
      group: {
        shape: {
          id: { type: 'string', required: true },
          direction: { type: 'enum', required: false, values: ['row', 'column'], default: 'column' },
          columns: { type: 'integer', required: false, min: 2, max: 4 },
          gap: { type: 'enum', required: false, values: ['s', 'm', 'l'] },
          parent: { type: 'string', required: false },
        },
        region: 'body',
        holds: true,
        elements: [],
      },
      host: {
        shape: {
          id: { type: 'string', required: true },
          height: { type: 'length', required: false },
          parent: { type: 'string', required: false },
        },
        region: 'body',
        keeps_node: true,
        slot: true,
        needs_pin_block: true,
        elements: [],
      },
    };
    const DASH = '–';
    const MODAL = 'dialog[open], [aria-modal="true"], .modal.show, .modal.in';
    const MARKS = [
      'data-hc-theme',
      'data-hc-look',
      'data-hc-palette',
      'data-hc-decor',
      'data-hc-motion-speed',
      'data-hc-motion-type',
    ];
    const tipOwn = (o, k) => Object.hasOwn(o, k);
    const tipObject = (v) => v !== null && typeof v === 'object' && !Array.isArray(v);
    const tipText = (v) => typeof v === 'string' && v.trim() !== '';
    const tipSaid = new Set();
    const note = (key, message) => {
      if (tipSaid.has(key)) return;
      tipSaid.add(key);
      console.warn(`${NAMES.who}: ${message}`);
    };

    const own = new WeakMap();
    const handles = new Set();
    const inner = new WeakMap();
    function* walk(from) {
      for (let node = from; node?.nodeType === 1; node = node.parentElement)
        yield { node, mine: own.get(node), attr: (name) => node.getAttribute(name) };
    }
    function first(from, pick) {
      for (const step of walk(from)) {
        const found = pick(step);
        if (found !== undefined) return found;
      }
      return undefined;
    }
    function layers(from, pick) {
      const out = [];
      for (const step of walk(from)) for (const entries of pick(step) ?? []) out.push({ node: step.node, entries });
      return out.reverse();
    }
    function merged(from, pick, base) {
      const out = { ...base };
      for (const { entries } of layers(from, pick)) for (const [key, value] of entries) out[key] = value;
      return out;
    }
    const tidyBlocks = (name, value) => {
      const list = Array.isArray(value) ? value : tipObject(value) ? [value] : null;
      if (!list) {
        note(`tpl|${name}`, `tooltip template "${name}" must be a list of blocks; it is left out.`);
        return null;
      }
      return list.filter((b, i) => {
        if (!tipObject(b) || typeof b.type !== 'string') {
          note(`blk|${name}|${i}`, `tooltip template "${name}" block ${i + 1} needs a "type"; it is left out.`);
          return false;
        }
        return true;
      });
    };
    function usable(blocks, where) {
      const slots = new Set();
      return sound(
        blocks.filter((b) => {
          if (keepsNode(b)) {
            const id = slotId(b.id);
            if (!id || slots.has(keptKey(b))) {
              note(
                `host|${where}|${id}`,
                `${where}: a ${b.type} block needs an "id" that no other ${b.type} block has; it is left out.`,
              );
              return false;
            }
            slots.add(keptKey(b));
          }
          if (registry.has(b.type)) return true;
          const later = RESERVED.includes(b.type) ? ' (it comes in a later version)' : '';
          note(
            `blk|${where}|${b.type}`,
            `${where}: no block "${b.type}" is registered${later}; it is left out until one is. Registered: ${[...registry.keys()].join(', ')}.`,
          );
          return false;
        }),
        where,
      );
    }
    const slotId = (v) => (tipText(v) || Number.isFinite(v) ? String(v) : '');
    const GROUP_DEPTH = 2;
    const hasParent = (b) => (typeof b.parent === 'string' && b.parent !== '') || Number.isFinite(b.parent);
    function sound(blocks, where) {
      if (!blocks.some((b) => holds(b) || hasParent(b))) return blocks;
      const said = (id, why) => note(`grp|${where}|${id}|${why}`, `${where}: ${why}; it is left out.`);
      const groups = new Map();
      for (const b of blocks) {
        if (!holds(b)) continue;
        const id = tipText(b.id) || Number.isFinite(b.id) ? String(b.id) : '';
        if (!id) said('?', 'a group needs an "id" that its blocks name in "parent"');
        else if (groups.has(id)) said(id, `a second group has the id "${id}" (an id is used once)`);
        else groups.set(id, b);
      }
      const levels = new Map();
      const levelOf = (b, chain) => {
        if (levels.has(b)) return levels.get(b);
        let n = 1;
        if (hasParent(b)) {
          const up = groups.get(String(b.parent));
          const what = holds(b) ? `the group "${b.id}"` : `a ${b.type} block`;
          if (!up) {
            said(`${b.type}|${b.id ?? ''}|${b.parent}`, `${what} names the parent "${b.parent}", which is no group`);
            n = 0;
          } else if (up === b || chain.includes(up)) {
            said(`loop|${b.id}`, `the groups "${b.id}" and "${b.parent}" hold each other`);
            n = 0;
          } else if (levelOf(up, [...chain, b]) === 0) {
            n = 0;
          } else n = levelOf(up, []) + 1;
        }
        if (holds(b) && n > GROUP_DEPTH) {
          said(
            `deep|${b.id}`,
            `the group "${b.id}" is ${n} deep, and groups go ${GROUP_DEPTH} deep at most; give its blocks to the group above it, or move it to the top level`,
          );
          n = 0;
        }
        levels.set(b, n);
        return n;
      };
      const stands = (b) => (holds(b) && groups.get(String(b.id)) !== b ? false : levelOf(b, []) > 0);
      let kept = blocks.filter(stands);
      for (let more = true; more; ) {
        more = false;
        const used = new Set(kept.filter(hasParent).map((b) => String(b.parent)));
        const next = kept.filter((b) => !holds(b) || used.has(String(b.id)));
        for (const b of kept) if (!next.includes(b)) said(String(b.id), `the group "${b.id}" holds no block`);
        more = next.length !== kept.length;
        kept = next;
      }
      return kept;
    }
    function treeOf(blocks) {
      const nodes = blocks.map((b) => ({ b, kids: [] }));
      const groups = new Map();
      for (const n of nodes) if (holds(n.b) && !groups.has(String(n.b.id))) groups.set(String(n.b.id), n);
      const top = [];
      for (const n of nodes) (hasParent(n.b) ? (groups.get(String(n.b.parent)) ?? { kids: top }).kids : top).push(n);
      return top;
    }
    function keptOf(content) {
      const out = [];
      const walk = (nodes) => {
        for (const { b, kids } of nodes) {
          if (keepsNode(b)) out.push(b);
          walk(kids);
        }
      };
      walk(treeOf(headFirst(content.blocks)));
      if (content.more) walk(treeOf(content.more.blocks));
      return out;
    }
    const slotsOf = (content) =>
      keptOf(content)
        .filter(isSlot)
        .map((b) => slotId(b.id));
    function placementWord(v, where) {
      const word = typeof v === 'string' ? v.trim() : '';
      if (PLACEMENTS.includes(word)) return word;
      note(
        `placement|${String(v)}`,
        `${where}: placement "${String(v)}" is not one of ${PLACEMENTS.join(', ')}; it reads as auto.`,
      );
      return 'auto';
    }
    const PRESET_NONE = 'none';
    const PRESET_ATTR = `${ATTR_PREFIX}-preset`;
    const SET_ATTR = `${ATTR_PREFIX}-set`;
    const presetCache = new Map();
    const presetData = (name) => {
      if (!Object.hasOwn(PRESET_TEXT, name)) return null;
      if (!presetCache.has(name)) presetCache.set(name, JSON.parse(PRESET_TEXT[name]));
      return presetCache.get(name);
    };
    function presetWord(v, where) {
      const word = typeof v === 'string' ? v.trim() : '';
      if (word === PRESET_NONE || presetData(word)) return word;
      note(
        `preset|${String(v)}`,
        `${where}: preset "${String(v)}" is not one of ${Object.keys(PRESET_TEXT).join(', ')} (or ${PRESET_NONE}); it reads as ${PRESET_NONE}.`,
      );
      return PRESET_NONE;
    }
    function presetAt(from) {
      return presetFrom(from)?.name ?? null;
    }
    function presetFrom(from) {
      return (
        first(from, ({ node, mine, attr }) => {
          const text = attr(PRESET_ATTR);
          let word = null;
          if (text !== null) word = presetWord(text, PRESET_ATTR);
          else if (mine && tipOwn(mine, 'preset')) word = mine.preset;
          if (word) return word === PRESET_NONE ? null : { name: word, node };
          return undefined;
        }) ?? null
      );
    }
    const CLASS_ATTR = `${ATTR_PREFIX}-class`;
    const CLASS_TOKEN = /^-?[_a-zA-Z][_a-zA-Z0-9-]*$/;
    const MORE_ON_ATTR = `${ATTR_PREFIX}-more-on`;
    const MORE_CUE_ATTR = `${ATTR_PREFIX}-more-cue`;
    function moreWord(v, words, where) {
      const word = typeof v === 'string' ? v.trim() : '';
      if (words.includes(word)) return word;
      note(
        `more|${where}|${String(v)}`,
        `${where}: "${String(v)}" is not ${words.join(' or ')}; it reads as ${words[0]}.`,
      );
      return words[0];
    }
    function classWord(v, where) {
      const out = [];
      for (const token of String(v).split(/\s+/).filter(Boolean)) {
        if (!CLASS_TOKEN.test(token))
          note(
            `class|${token}`,
            `${where}: "${token}" is not a class name (letters, digits, - and _, not starting with a digit); it is left out.`,
          );
        else if (token.startsWith(CSS))
          note(
            `class|${token}`,
            `${where}: "${token}" starts with "${CSS}", which the tip's own classes use; it is left out.`,
          );
        else if (!out.includes(token)) out.push(token);
      }
      return out;
    }
    function classesAt(from) {
      return (
        first(from, ({ mine, attr }) => {
          const text = attr(CLASS_ATTR);
          if (text !== null) return classWord(text, CLASS_ATTR);
          if (mine && tipOwn(mine, 'class')) return mine.class;
          return undefined;
        }) ?? []
      );
    }
    const classAdded = new WeakMap();
    function classed(box, anchor) {
      const want = classesAt(anchor);
      const had = classAdded.get(box) ?? [];
      for (const token of had) if (!want.includes(token)) box.classList.remove(token);
      const added = [];
      for (const token of want) {
        if (had.includes(token) || !box.classList.contains(token)) {
          box.classList.add(token);
          added.push(token);
        }
      }
      if (added.length) classAdded.set(box, added);
      else classAdded.delete(box);
    }
    function unclass(box) {
      for (const token of classAdded.get(box) ?? []) box.classList.remove(token);
      classAdded.delete(box);
    }
    const OPEN_ATTR = `${ATTR_PREFIX}-open`;
    const PART = `[${ATTR_PREFIX}-part]`;
    function markOpen(el, kind) {
      if (el?.nodeType === 1 && el.getAttribute(OPEN_ATTR) !== kind) el.setAttribute(OPEN_ATTR, kind);
    }
    function unmarkOpen(el, kind) {
      if (el?.nodeType === 1 && el.getAttribute(OPEN_ATTR) === kind) el.removeAttribute(OPEN_ATTR);
    }
    const ANCHOR_ATTR = `${ATTR_PREFIX}-anchor`;
    const JOIN_ATTR = `${ATTR_PREFIX}-join`;
    const ARROW_ATTR = `${ATTR_PREFIX}-arrow`;
    function joinWord(v, where) {
      const word = typeof v === 'string' ? v.trim() : '';
      if (JOINS.includes(word)) return word;
      if (typeof v !== 'string' || word) {
        note(
          `join|${where}|${String(v)}`,
          `${where}: "${String(v)}" is not one of ${JOINS.join(', ')}; it reads as ${JOINS[0]}.`,
        );
      }
      return JOINS[0];
    }
    function joinAt(from) {
      const pf = presetFrom(from);
      const pd = pf ? presetData(pf.name) : null;
      return (
        first(from, ({ node, mine, attr }) => {
          const joinText = attr(JOIN_ATTR);
          if (joinText !== null) return joinWord(joinText, JOIN_ATTR);
          if (mine && tipOwn(mine, 'join')) return mine.join;
          const arrowText = attr(ARROW_ATTR);
          if (arrowText !== null) {
            const on = arrowText.trim().toLowerCase() !== 'false';
            return on && pd?.arrow !== false ? 'arrow' : 'none';
          }
          if (mine && tipOwn(mine, 'arrow')) return mine.arrow && pd?.arrow !== false ? 'arrow' : 'none';
          if (pf && node === pf.node) {
            if (pd.join) return pd.join;
            if (pd.arrow === false) return 'none';
          }
          return undefined;
        }) ?? JOINS[0]
      );
    }
    function anchorWord(v, where) {
      const word = typeof v === 'string' ? v.trim() : '';
      if (ANCHORS.includes(word)) return word;
      if (typeof v !== 'string' || word) {
        note(
          `anchor|${where}|${String(v)}`,
          `${where}: "${String(v)}" is not ${ANCHORS.join(' or ')}; it reads as ${ANCHORS[0]}.`,
        );
      }
      return ANCHORS[0];
    }
    function anchorAt(from) {
      return (
        first(from, ({ mine, attr }) => {
          const text = attr(ANCHOR_ATTR);
          if (text !== null) return anchorWord(text, ANCHOR_ATTR);
          if (mine && tipOwn(mine, 'anchor')) return mine.anchor;
          return undefined;
        }) ?? ANCHORS[0]
      );
    }
    const REPLACED = 'img, svg, canvas, video, iframe, input, select, textarea, button, meter, progress, object, embed';
    function contentBox(el) {
      const doc = el.ownerDocument;
      const view = doc.defaultView;
      if (!view) return null;
      const rects = [];
      const take = (parent) => {
        for (const c of parent.childNodes) {
          if (c.nodeType === 3) {
            if (!c.nodeValue.trim()) continue;
            const range = doc.createRange();
            range.selectNodeContents(c);
            rects.push(...range.getClientRects());
          } else if (c.nodeType === 1 && !c.hidden && !c.classList.contains(`${CSS}-desc`)) {
            const style = view.getComputedStyle(c);
            if (style.display === 'none' || style.visibility === 'hidden') continue;
            if (style.display === 'contents' || (!style.display.startsWith('inline') && !c.matches(REPLACED))) take(c);
            else rects.push(...c.getClientRects());
          }
        }
      };
      take(el);
      const seen = rects.filter((r) => r.width > 0 && r.height > 0).sort((a, b) => a.top - b.top);
      if (!seen.length) return null;
      let left = Number.POSITIVE_INFINITY;
      let right = Number.NEGATIVE_INFINITY;
      let top = seen[0].top;
      let bottom = seen[0].bottom;
      for (const r of seen) {
        const mid = (r.top + r.bottom) / 2;
        if (mid > bottom + 1 || mid < top - 1) return null;
        left = Math.min(left, r.left);
        right = Math.max(right, r.right);
        top = Math.min(top, r.top);
        bottom = Math.max(bottom, r.bottom);
      }
      return { left, right, top, bottom, width: right - left, height: bottom - top };
    }
    const aimAt = (item, anchor, line) => {
      const at = item && anchor.contains(item) ? item : anchor;
      return !line && anchorAt(at) === ANCHORS[1] ? contentBox(at) : null;
    };
    const CODE_FILL = 'color-mix(in srgb, var(--hc-i-tip-ink) 12%, transparent)';
    const dressed = new WeakMap();
    const THEMED = `data-${CSS}-themed`;
    function dress(box, anchor, mode) {
      const at = presetFrom(anchor);
      const preset = at ? presetData(at.name) : null;
      const set = preset ? presetValues(preset, mode) : {};
      const root = anchor.ownerDocument.documentElement;
      const above = preset ? (at.node === root ? root : at.node.parentElement) : box.parentElement;
      const carried = declaredAt(anchor, above, CARRIED, { stop: preset ? at.node : null });
      for (const [prop, value] of carried) set[prop] = value;
      if (preset) {
        const outer = set['--hc-tip-shadow'] ?? set.shadow;
        delete set['--hc-tip-shadow'];
        set.shadow = outerShadow(outer, set['--hc-tip-inset-shadow'] ?? set['inset-shadow'] ?? 'initial');
      }
      Object.assign(set, buttonSettings(anchor, preset, at, root));
      if (preset && set[`${PRIV}-button-radius`] === '50%' && !carried.has('--hc-tip-buttons-radius'))
        set['buttons-radius'] = 'initial';
      for (const [prop, value] of declaredAt(anchor, box.parentElement, ['layer'])) set[prop] = value;
      const shapeSize = `${PRIV}-shape-size`;
      if (set[shapeSize] !== undefined && set[shapeSize] !== null)
        set[shapeSize] = shapeSizeOf(set[`${PRIV}-shape`] ?? SHAPES[0], set[shapeSize]);
      const made = Object.entries(set)
        .filter(([, value]) => value !== undefined && value !== null)
        .map(([prop, value]) => [prop.startsWith('--') ? prop : `--hc-tip-${prop}`, String(value)]);
      const name = preset ? at.name : null;
      if (box.getAttribute(PRESET_ATTR) !== name) {
        if (name) box.setAttribute(PRESET_ATTR, name);
        else box.removeAttribute(PRESET_ATTR);
      }
      const shape = set[`${PRIV}-shape`];
      if ((box.dataset.shape ?? null) !== (shape ?? null)) {
        if (shape) box.dataset.shape = shape;
        else delete box.dataset.shape;
      }
      const now = new Set(made.map(([prop]) => prop));
      for (const prop of dressed.get(box) ?? []) if (!now.has(prop)) box.style.removeProperty(prop);
      for (const [prop, value] of made)
        if (box.style.getPropertyValue(prop) !== value) box.style.setProperty(prop, value);
      if (now.size) dressed.set(box, [...now]);
      else dressed.delete(box);
      const style = box.ownerDocument.defaultView?.getComputedStyle(box);
      const themed = style
        ? BLOCK_KEYS.filter((key) => style.getPropertyValue(`--hc-tip-${key}`).trim() !== '').join(' ')
        : '';
      if ((box.getAttribute(THEMED) ?? '') !== themed) {
        if (themed) box.setAttribute(THEMED, themed);
        else box.removeAttribute(THEMED);
      }
    }
    const themeValue = (suffix, v) => {
      if (typeof v === 'boolean') return v ? '1' : '0';
      if (typeof v === 'number' && THEME.bare[suffix]) return `${v}${THEME.bare[suffix]}`;
      return v === undefined || v === null ? null : String(v);
    };
    function presetTheme(p, mode) {
      const s = p[mode] ?? p.light;
      const pick = (o, key) => o?.[key.replace(/-/g, '_')];
      const out = Object.fromEntries(THEME_KEYS.map((key) => [key, 'initial']));
      for (const key of ['font-size', 'space', 'space-x', 'line-width', 'focus-width'])
        if (pick(p, key) !== undefined) out[key] = themeValue(key, pick(p, key));
      for (const key of THEME.modes) {
        const v = pick(s, key) ?? pick(p.light, key);
        if (v !== undefined) out[key] = v;
      }
      for (const [block, entry] of Object.entries(p.blocks ?? {})) {
        for (const suffix of Object.hasOwn(THEME.blocks, block) ? THEME.blocks[block] : []) {
          const v = THEME.colours.includes(suffix)
            ? (pick(entry?.[mode], suffix) ?? pick(entry?.light, suffix))
            : pick(entry, suffix);
          if (v !== undefined) out[`${block}-${suffix}`] = themeValue(suffix, v);
        }
      }
      return out;
    }
    const motionConfigs = new WeakMap();
    const presetMotion = (p) => {
      const m = p?.motion;
      if (typeof m === 'string') return { enter: m };
      return tipObject(m) ? m : null;
    };
    function motionSettingAt(from) {
      return merged(from, ({ mine }) => (mine?.motion ? [mine.motion] : []), DEFAULT_MOTION);
    }
    const MOTION_VAR = '--hc-tip-motion';
    function motionAt(anchor, box) {
      const out = { ...DEFAULT_MOTION };
      const activePreset = presetFrom(anchor);
      const pm = activePreset ? presetMotion(presetData(activePreset.name)) : null;
      let enterNode = null;
      const parts = layers(anchor, ({ node, mine }) => {
        const found = [];
        if (mine?.motion?.size) found.push([...mine.motion]);
        if (pm && node === activePreset.node) found.push(Object.entries(pm));
        return found;
      });
      for (const { node, entries } of parts) {
        for (const [k, v] of entries) {
          if (tipOwn(MOTION_WORDS, k) && MOTION_WORDS[k].includes(v)) {
            out[k] = v;
            if (k === 'enter') enterNode = node;
          }
        }
      }
      const root = anchor.ownerDocument.documentElement;
      const above = enterNode === root ? root : enterNode?.parentElement;
      const css = enterNode
        ? declaredAt(anchor, above, ['motion'], { stop: enterNode }).get(MOTION_VAR)
        : cssProp(box, MOTION_VAR);
      if (MOTION_CSS.includes(css)) out.enter = css;
      return out;
    }
    const SETTING_VARS = {
      gap: (n) => ({ [`${PRIV}-gap-px`]: `${Number.isFinite(n) ? n : GAP}px` }),
      buttons_offset: (n) => ({ [`${PRIV}-buttons-offset`]: Number.isFinite(n) ? `${n}px` : null }),
      buttons_chip: (on) => ({
        [`${PRIV}-buttons-fill`]: on === true ? `var(${PRIV}-bg)` : null,
        [`${PRIV}-buttons-edge`]: on === true ? `var(${PRIV}-edge)` : null,
        [`${PRIV}-buttons-shadow`]: on === true ? 'var(--hc-shadow-1)' : null,
      }),
      buttons_shape: (shape) => ({
        [`${PRIV}-button-radius`]: shape === BUTTON_SHAPES[1] ? '50%' : null,
        [`${PRIV}-buttons-corner`]:
          shape === BUTTON_SHAPES[1] ? `calc(var(${PRIV}-button) / 2 + var(--hc-line-width, 1px))` : null,
      }),
      shape: (shape) => ({ [`${PRIV}-shape`]: SHAPES.includes(shape) && shape !== SHAPES[0] ? shape : null }),
      join_size: (n) => ({ [`${PRIV}-join-size`]: Number.isFinite(n) ? String(n) : null }),
      shape_size: (n) => ({ [`${PRIV}-shape-size`]: Number.isFinite(n) ? String(n) : null }),
      join_anchor: (word) => ({ [`${PRIV}-join-anchor`]: JOIN_ANCHORS.includes(word) ? word : null }),
    };
    const numberText = (row) =>
      row.grammar === 'css_length'
        ? /^(-?(?:\d+\.?\d*|\.\d+))(?:px)?$/i
        : new RegExp(`^(${row.min < 0 ? '-?' : ''}${row.whole ? '\\d+' : '(?:\\d+(?:\\.\\d+)?|\\.\\d+)'})(?:px)?$`);
    function settingReader(row) {
      if (row.type === 'flag') return (text) => (text === '1' ? true : text === '0' ? false : undefined);
      if (row.type === 'word') return (text) => (row.values.includes(text) ? text : undefined);
      const shape = numberText(row);
      return (text) => {
        const m = shape.exec(text);
        if (!m) return undefined;
        const n = Number(m[1]);
        if (row.outOfRange === 'clamp') return Math.min(row.max, Math.max(row.min, n));
        return n >= row.min && n <= row.max ? n : undefined;
      };
    }
    const BUTTON_SETTINGS = Object.entries(SETTINGS).map(([key, row]) => ({
      key,
      ...row,
      read: settingReader(row),
      vars: SETTING_VARS[key],
    }));
    const readGap = BUTTON_SETTINGS.find((row) => row.key === 'gap').read;
    function buttonSettings(anchor, preset, at, root) {
      const above = preset && at.node !== root ? at.node.parentElement : null;
      const keys = BUTTON_SETTINGS.map((row) => row.set);
      const found = declaredAt(anchor, above, keys, { stop: above ? at.node : null, inline: true });
      const out = {};
      for (const row of BUTTON_SETTINGS) {
        const prop = `--hc-tip-${row.set}`;
        const text = found.get(prop);
        if (text === undefined || text === 'initial') continue;
        const value = row.read(text);
        if (value === undefined) note(`setting|${prop}|${text}`, `${prop} must be ${row.say}; "${text}" is ignored.`);
        else Object.assign(out, row.vars(value));
      }
      return out;
    }
    function shapeSizeOf(shape, raw) {
      const n = dependentSize('shape_size', shape, raw);
      return n === undefined ? null : `${n}px`;
    }
    function dependentSize(key, kind, raw, quiet = false) {
      const row = SETTINGS[key];
      const spec = row.by[kind];
      const n = Number(raw);
      if (spec && Number.isFinite(n) && n >= spec.min && n <= spec.max && (!spec.whole || Number.isInteger(n)))
        return n;
      if (!quiet) {
        const words = (what) => row.notes[what].replace('{kind}', kind);
        const range = spec ? `${spec.min} to ${spec.max}${spec.whole ? ', a whole number' : ''}` : '';
        note(
          `${row.set}|${kind}|${raw}`,
          spec
            ? `--hc-tip-${row.set} ${raw} does not fit ${words('misfit')} (${range}); ${spec.size} is used.`
            : `--hc-tip-${row.set} ${raw} is ignored: ${words('unsized')}.`,
        );
      }
      return undefined;
    }
    const outerShadow = (outer, inset) =>
      inset !== 'initial' && String(outer).trim().toLowerCase() === 'none' ? '0 0 transparent' : outer;
    function presetValues(p, mode) {
      const s = p[mode] ?? p.light;
      const theme = presetTheme(p, mode);
      const codeFill = theme['code-bg'] !== 'initial' ? theme['code-bg'] : null;
      return {
        ...theme,
        radius: `${p.radius}px`,
        font: p.font ?? 'initial',
        size: p.size,
        bg: s.bg,
        ink: s.ink,
        line: s.line,
        'code-bg': codeFill ?? s.code_bg ?? CODE_FILL,
        shadow: outerShadow(s.shadow ?? p.light.shadow ?? 'var(--hc-shadow-2)', theme['inset-shadow']),
        'max-width': `${p.max_width ?? 320}px`,
        'pin-width': `${p.pin_width ?? 420}px`,
        ...(p.more_height === undefined ? {} : { 'more-max-height': `${p.more_height}px` }),
        motion: 'initial',
        ...Object.assign({}, ...BUTTON_SETTINGS.map((row) => row.vars(p[row.key]))),
      };
    }
    function delayAt(anchor) {
      const at = presetFrom(anchor);
      const root = anchor.ownerDocument.documentElement;
      const above = at && (at.node === root ? root : at.node.parentElement);
      const css = at
        ? declaredAt(anchor, above, ['delay'], { stop: at.node }).get('--hc-tip-delay')
        : cssProp(anchor, '--hc-tip-delay');
      const ms = Number.parseFloat(css);
      if (Number.isFinite(ms) && ms >= 0 && ms <= 800) return ms;
      return (at && presetData(at.name).delay) ?? HINT_DELAY;
    }
    function tooltip(settings, el) {
      const at = el ?? document.documentElement;
      if (settings !== undefined && settings !== null) {
        if (!tipObject(settings))
          note(
            'settings',
            'tooltip: give { tooltip, tooltip_template, tooltip_templates, tooltip_placement, tooltip_arrow, ' +
              'tooltip_join, tooltip_class, tooltip_anchor, tooltip_preset, tooltip_labels, tooltip_icons, ' +
              'tooltip_motion, tooltip_more_template, tooltip_more_on, tooltip_more_cue, ' +
              'tooltip_more_height, tooltip_pin_handle } (or nothing to read the setting).',
          );
        else {
          const mine = own.get(at) ?? {};
          if (tipOwn(settings, 'tooltip')) {
            const v = settings.tooltip;
            if (v === null || v === undefined) delete mine.tooltip;
            else if (typeof v === 'boolean') mine.tooltip = v;
            else note(`tooltip|${String(v)}`, 'tooltip: "tooltip" must be true or false; kept the old value.');
          }
          if (tipOwn(settings, 'tooltip_template')) {
            const v = settings.tooltip_template;
            if (v === null || v === undefined) delete mine.tooltip_template;
            else if (tipText(v)) mine.tooltip_template = v;
            else
              note(
                `template|${String(v)}`,
                'tooltip: "tooltip_template" must be a template\'s name; kept the old value.',
              );
          }
          if (tipOwn(settings, 'tooltip_placement')) {
            const v = settings.tooltip_placement;
            if (v === null || v === undefined) delete mine.placement;
            else mine.placement = placementWord(v, 'tooltip');
          }
          if (tipOwn(settings, 'tooltip_arrow')) {
            const v = settings.tooltip_arrow;
            if (v === null || v === undefined) delete mine.arrow;
            else if (typeof v === 'boolean') mine.arrow = v;
            else note(`arrow|${String(v)}`, 'tooltip: "tooltip_arrow" must be true or false; kept the old value.');
          }
          if (tipOwn(settings, 'tooltip_join')) {
            const v = settings.tooltip_join;
            if (v === null || v === undefined) delete mine.join;
            else if (typeof v === 'string' && JOINS.includes(v.trim())) mine.join = v.trim();
            else
              note(
                `join|${String(v)}`,
                `tooltip: "tooltip_join" "${String(v)}" must be one of ${JOINS.join(', ')}; kept the old value.`,
              );
          }
          if (tipOwn(settings, 'tooltip_pin_handle')) {
            const v = settings.tooltip_pin_handle;
            if (v === null || v === undefined) delete mine.pin_handle;
            else if (typeof v === 'boolean') mine.pin_handle = v;
            else
              note(
                `pin-handle|${String(v)}`,
                'tooltip: "tooltip_pin_handle" must be true or false; kept the old value.',
              );
          }
          if (tipOwn(settings, 'tooltip_class')) {
            const v = settings.tooltip_class;
            if (v === null || v === undefined) delete mine.class;
            else if (typeof v === 'string') mine.class = classWord(v, 'tooltip');
            else
              note(`classes|${String(v)}`, 'tooltip: "tooltip_class" must be class names as text; kept the old value.');
          }
          if (tipOwn(settings, 'tooltip_anchor')) {
            const v = settings.tooltip_anchor;
            if (v === null || v === undefined) delete mine.anchor;
            else mine.anchor = anchorWord(v, 'tooltip_anchor');
          }
          if (tipOwn(settings, 'tooltip_preset')) {
            const v = settings.tooltip_preset;
            if (v === null || v === undefined) delete mine.preset;
            else mine.preset = presetWord(v, 'tooltip');
          }
          if (tipOwn(settings, 'tooltip_templates')) {
            const v = settings.tooltip_templates;
            if (v === null || v === undefined) delete mine.templates;
            else if (Array.isArray(v) && !v.length) mine.templates = new Map();
            else if (!tipObject(v))
              note('templates', 'tooltip: "tooltip_templates" must be { name: [blocks] }; kept the old value.');
            else {
              mine.templates = new Map();
              for (const [name, blocks] of Object.entries(v)) {
                const tidy = tidyBlocks(name, blocks);
                if (tidy) mine.templates.set(name, tidy);
              }
            }
          }
          if (tipOwn(settings, 'tooltip_labels')) {
            const v = settings.tooltip_labels;
            if (v === null || v === undefined) delete mine.labels;
            else if (Array.isArray(v) && !v.length) mine.labels = new Map();
            else if (!tipObject(v)) note('labels', 'tooltip: "tooltip_labels" must be { key: text }.');
            else {
              mine.labels = new Map();
              for (const [k, t] of Object.entries(v)) {
                if (!tipOwn(DEFAULT_LABELS, k)) note(`label-key|${k}`, `tooltip: "${k}" is not a label; left out.`);
                else if (t !== null && t !== undefined)
                  tipText(t)
                    ? mine.labels.set(k, t)
                    : note(`label-val|${k}|${String(t)}`, `tooltip: label "${k}" must be text; left out.`);
              }
            }
          }
          if (tipOwn(settings, 'tooltip_icons')) {
            const v = settings.tooltip_icons;
            if (v === null || v === undefined) delete mine.icons;
            else if (Array.isArray(v) && !v.length) mine.icons = new Map();
            else if (!tipObject(v)) note('icons', 'tooltip: "tooltip_icons" must be { key: html }.');
            else {
              mine.icons = new Map();
              for (const [k, t] of Object.entries(v)) {
                if (!tipOwn(ICONS, k)) note(`icon-key|${k}`, `tooltip: "${k}" is not an icon; left out.`);
                else if (t !== null && t !== undefined)
                  tipText(t) || (t === '' && ICONS[k] === '')
                    ? mine.icons.set(k, t)
                    : note(`icon-val|${k}|${String(t)}`, `tooltip: icon "${k}" must be text; left out.`);
              }
            }
          }
          if (tipOwn(settings, 'tooltip_motion')) {
            const v = settings.tooltip_motion;
            if (v === null || v === undefined) delete mine.motion;
            else if (Array.isArray(v) && !v.length) mine.motion = new Map();
            else if (!tipObject(v)) note('motion', 'tooltip: "tooltip_motion" must be { enter, exit, speed, move }.');
            else {
              mine.motion = new Map();
              for (const [k, w] of Object.entries(v)) {
                if (!tipOwn(MOTION_WORDS, k)) note(`motion-key|${k}`, `tooltip: "${k}" is not a motion key; left out.`);
                else if (w !== null && w !== undefined)
                  typeof w === 'string' && MOTION_WORDS[k].includes(w)
                    ? mine.motion.set(k, w)
                    : note(
                        `motion-val|${k}|${String(w)}`,
                        `tooltip: motion "${k}" must be ${MOTION_WORDS[k].join(', ')}; left out.`,
                      );
              }
            }
          }
          if (tipOwn(settings, 'tooltip_more_template')) {
            const v = settings.tooltip_more_template;
            if (v === null || v === undefined) delete mine.tooltip_more_template;
            else if (tipText(v)) mine.tooltip_more_template = v;
            else
              note(
                `more-template|${String(v)}`,
                'tooltip: "tooltip_more_template" must be a template\'s name; kept the old value.',
              );
          }
          for (const [key, words, own_key] of [
            ['tooltip_more_on', MORE_ON, 'more_on'],
            ['tooltip_more_cue', MORE_CUE, 'more_cue'],
          ]) {
            if (!tipOwn(settings, key)) continue;
            const v = settings[key];
            if (v === null || v === undefined) delete mine[own_key];
            else mine[own_key] = moreWord(v, words, 'tooltip');
          }
          if (tipOwn(settings, 'tooltip_more_height')) {
            const v = settings.tooltip_more_height;
            if (v === null || v === undefined) delete mine.more_height;
            else if (lengthOf(v)) mine.more_height = lengthOf(v);
            else
              note(
                `more-height|${String(v)}`,
                'tooltip: "tooltip_more_height" must be a length such as 12rem, 40vh or 240 (pixels); kept the old value.',
              );
          }
          own.set(at, mine);
          for (const h of handles) if (h.under(at)) h.redescribe();
        }
      }
      const got = settingsAt(at);
      const more = got.more();
      const templates = {};
      for (const { mine } of walk(at)) {
        for (const [name, blocks] of mine?.templates ?? []) if (!tipOwn(templates, name)) templates[name] = blocks;
      }
      const join = joinAt(at);
      return {
        tooltip: got.tooltip,
        tooltip_template: got.tooltip_template,
        tooltip_templates: templates,
        tooltip_placement: got.placement,
        tooltip_arrow: join === 'arrow',
        tooltip_join: join,
        tooltip_class: classesAt(at).join(' ') || null,
        tooltip_anchor: anchorAt(at),
        tooltip_preset: presetAt(at),
        tooltip_labels: got.labels,
        tooltip_icons: got.icons,
        tooltip_motion: motionSettingAt(at),
        tooltip_more_template: got.more_template,
        tooltip_more_on: more.on,
        tooltip_more_cue: more.cue,
        tooltip_more_height: more.height,
        tooltip_pin_handle: pinHandleAt(at),
      };
    }
    function pinHandleAt(at) {
      return first(at, ({ mine }) => (mine && tipOwn(mine, 'pin_handle') ? mine.pin_handle : undefined)) ?? false;
    }
    function settingsAt(el) {
      const nearest = (key) =>
        first(el, ({ node, mine }) => (mine && tipOwn(mine, key) ? { value: mine[key], node } : undefined)) ?? null;
      const on = nearest('tooltip');
      const name = nearest('tooltip_template');
      const placed = nearest('placement');
      const arrow = nearest('arrow');
      const longName = nearest('tooltip_more_template');
      const template = (wanted) => first(el, ({ mine }) => mine?.templates?.get(wanted)) ?? null;
      const more = () => {
        const out = { on: MORE_ON[0], cue: MORE_CUE[0], height: null };
        const seen = new Set();
        for (const { mine, attr } of walk(el)) {
          if (seen.size >= 3) break;
          for (const [key, name, words, setting] of [
            ['on', MORE_ON_ATTR, MORE_ON, 'more_on'],
            ['cue', MORE_CUE_ATTR, MORE_CUE, 'more_cue'],
          ]) {
            if (seen.has(key)) continue;
            const given = attr(name);
            if (given !== null) out[key] = moreWord(given, words, name);
            else if (mine && tipOwn(mine, setting)) out[key] = mine[setting];
            else continue;
            seen.add(key);
          }
          if (!seen.has('height') && mine && tipOwn(mine, 'more_height')) {
            out.height = mine.more_height;
            seen.add('height');
          }
        }
        return out;
      };
      return {
        tooltip: on?.value !== false,
        tooltip_template: name?.value ?? null,
        named_at: name?.node ?? null,
        more_template: longName?.value ?? null,
        more_named_at: longName?.node ?? null,
        more,
        template,
        placement: placed?.value ?? 'auto',
        arrow: arrow?.value !== false,
        labels: labelsAt(el),
        icons: iconsAt(el),
      };
    }

    const recordOf = (rec) => ({
      tip_index: rec.index + 1,
      tip_id: String(rec.id),
      ...(tipObject(rec.row) ? rec.row : {}),
    });
    function contentOf(rec, at, { over = null, label = false } = {}) {
      if (!rec) return null;
      const reason = tipText(rec.reason) ? rec.reason : null;
      const row = tipObject(rec.row) ? rec.row : {};
      let blocks = null;
      let literal = false;
      let longForm = null;
      const templated = rec.row !== null;
      if (at.tooltip && Array.isArray(over) && over.length) blocks = usable(over, "a part's tooltip");
      else if (at.tooltip && templated) {
        const t = row.tooltip;
        if (typeof t === 'string' && t.trim() !== '') {
          blocks = [{ type: 'text', text: t }];
          literal = true;
        } else if (typeof t === 'number' && Number.isFinite(t)) {
          blocks = [{ type: 'text', text: String(env.num(t)) }];
          literal = true;
        } else if (t !== null && t !== undefined && typeof t !== 'string' && typeof t !== 'number') {
          note(
            `row-tooltip|${rec.id}`,
            `the tooltip of ${String(rec.id)} must be text (a list of blocks comes in a later version); it has none.`,
          );
        }
        const named = rec.own_template_only && !at.own_template ? null : at.tooltip_template;
        if (!blocks && named) {
          const found = at.template(named);
          if (found) blocks = usable(found, `tooltip template "${named}"`);
          else note(`no-template|${named}`, `tooltip template "${named}" is not defined; no tooltip is drawn from it.`);
        }
        longForm = moreOf(rec, row, at, blocks);
      }
      const first = label && (tipText(rec.label) || Number.isFinite(rec.label)) ? String(rec.label) : '';
      if (!blocks && !reason && !first) return null;
      return {
        blocks: blocks ?? [],
        literal,
        record: recordOf(rec),
        reason,
        rec,
        label: first,
        prefix: rec.reason_prefix === true,
        labels: at?.labels ?? DEFAULT_LABELS,
        icons: at?.icons ?? ICONS,
        more: longForm,
      };
    }
    function moreOf(rec, row, at, blocks) {
      let long = null;
      let literal = false;
      const t = row.tooltip_more;
      if (tipText(t) || (typeof t === 'number' && Number.isFinite(t))) {
        long = [{ type: 'text', text: typeof t === 'number' ? String(env.num(t)) : t }];
        literal = true;
      } else if (t !== null && t !== undefined && t !== '' && typeof t !== 'string') {
        note(`row-more|${rec.id}`, `the long form of ${String(rec.id)} must be text; it has none.`);
      } else if (!(rec.own_template_only && !at.own_more_template) && at.more_template) {
        const found = at.template(at.more_template);
        if (found) long = usable(found, `tooltip more template "${at.more_template}"`);
        else
          note(
            `no-more-template|${at.more_template}`,
            `more template "${at.more_template}" is not defined; no long form.`,
          );
      }
      if (!long?.length) return null;
      if (!blocks?.length) {
        note(
          `more-alone|${literal ? rec.id : at.more_template}`,
          `${literal ? rec.id : at.more_template} has a long form but no short form; a long form alone draws nothing.`,
        );
        return null;
      }
      const taken = new Set(blocks.filter(keepsNode).map(keptKey));
      const kept = long.filter((b) => {
        if (!keepsNode(b) || !taken.has(keptKey(b))) return true;
        note(
          `more-host|${slotId(b.id)}`,
          `${b.type} block "${slotId(b.id)}" is in the short form already; left out of the long form.`,
        );
        return false;
      });
      if (!kept.length) return null;
      const m = at.more();
      return { blocks: kept, literal, on: m.on, cue: m.cue, height: m.height, canPin: false };
    }

    function valueWords(v, filter, field) {
      if (v === null || v === undefined || v === '') return DASH;
      if (typeof v === 'number') {
        if (!Number.isFinite(v)) return DASH;
        if (!filter) return env.format(v);
        return env.format(v, { digits: filter.digits, percent: filter.name === 'percent' });
      }
      if (typeof v === 'string') {
        if (filter) note(`filter-text|${field}`, `"${field}" is text, so its ${filter.name} filter is skipped.`);
        return v;
      }
      if (typeof v === 'boolean') return String(v);
      note(`value|${field}`, `"${field}" holds a list or an object; a tip shows a dash for it.`);
      return DASH;
    }
    const PH = { open: '{{', close: '}}', filter: '|', arg: ':' };
    const FILTERS = {
      number: { required: false, pattern: /^[0-9]+$/, min: 0, max: 100 },
      percent: { required: false, pattern: /^[0-9]+$/, min: 0, max: 100 },
    };
    function filterOf(word, shown) {
      const at = word.indexOf(PH.arg);
      const name = (at < 0 ? word : word.slice(0, at)).trim();
      const arg = at < 0 ? '' : word.slice(at + 1).trim();
      const spec = tipOwn(FILTERS, name) ? FILTERS[name] : null;
      let bad = word.includes(PH.filter) || !spec;
      if (!bad && (at >= 0 || spec.required)) {
        bad = !spec.pattern.test(arg) || Number(arg) < spec.min || Number(arg) > spec.max;
      }
      if (bad) {
        note(`filter|${shown}`, `the tooltip placeholder ${shown} has a filter it can't use; it shows as written.`);
        return null;
      }
      return { name, digits: at < 0 ? null : Number(arg) };
    }
    function expand(text, record) {
      const pieces = [];
      const all = String(text);
      let pos = 0;
      for (;;) {
        const start = all.indexOf(PH.open, pos);
        if (start < 0) break;
        const end = all.indexOf(PH.close, start + PH.open.length);
        if (end < 0) {
          note(`open|${all}`, `a tooltip placeholder "${PH.open}" never closes in "${all}"; it shows as typed.`);
          break;
        }
        if (start > pos) pieces.push({ text: all.slice(pos, start) });
        const inner = all.slice(start + PH.open.length, end);
        const shown = PH.open + inner + PH.close;
        const bar = inner.indexOf(PH.filter);
        const field = (bar < 0 ? inner : inner.slice(0, bar)).trim();
        const filter = bar < 0 ? undefined : filterOf(inner.slice(bar + 1).trim(), shown);
        if (!field || field.includes(PH.open) || filter === null) {
          note(`field|${shown}`, `the tooltip placeholder ${shown} names no field it can show; it shows as written.`);
          pieces.push({ value: shown });
        } else if (!tipOwn(record, field)) {
          note(`field|${field}`, `the tooltip placeholder "${field}" is not in the record; it shows a dash.`);
          pieces.push({ value: DASH });
        } else pieces.push({ value: valueWords(record[field], filter ?? null, field) });
        pos = end + PH.close.length;
      }
      if (pos < all.length) pieces.push({ text: all.slice(pos) });
      return pieces;
    }
    const asMarkdown = (pieces) =>
      pieces.map((p) => (p.text !== undefined ? p.text : env.markdown.escape(p.value))).join('');
    const asWords = (pieces) => pieces.map((p) => (p.text !== undefined ? p.text : p.value)).join('');
    const wordsOf = (content, text, literal = content.literal) =>
      literal ? String(text ?? '') : asWords(expand(text ?? '', content.record));
    const markdownOf = (content, text, literal = content.literal) =>
      literal ? String(text ?? '') : asMarkdown(expand(text ?? '', content.record));
    const UNFILLED = 'script, style, textarea, title, noscript, template';
    let inertDoc = null;
    function htmlOf(source, fill) {
      inertDoc ??= document.implementation.createHTMLDocument('');
      const t = inertDoc.createElement('template');
      t.innerHTML = String(source ?? '');
      const walk = inertDoc.createTreeWalker(t.content, NodeFilter.SHOW_TEXT);
      for (let n = walk.nextNode(); n; n = walk.nextNode())
        if (n.data.includes(PH.open) && !n.parentElement?.closest(UNFILLED)) n.data = fill(n.data);
      return t.content;
    }
    const PARTS =
      'address, article, aside, blockquote, dd, div, dl, dt, figcaption, figure, footer, h1, h2, h3, h4, h5, h6, ' +
      'header, li, main, nav, ol, option, p, pre, section, table, td, th, tr, ul';
    function htmlWords(frag) {
      const out = [];
      let part;
      const walk = frag.ownerDocument.createTreeWalker(frag, NodeFilter.SHOW_ELEMENT | NodeFilter.SHOW_TEXT);
      for (let n = walk.nextNode(); n; n = walk.nextNode()) {
        if (n.nodeType === Node.ELEMENT_NODE) {
          if (n.tagName === 'BR') out.push(' ');
          continue;
        }
        if (n.parentElement?.closest(`${UNFILLED}, [hidden], [aria-hidden="true"]`)) continue;
        const here = n.parentElement?.closest(PARTS) ?? null;
        if (here !== part) out.push(' ');
        part = here;
        out.push(n.data);
      }
      return out.join('').replace(/\s+/g, ' ').trim();
    }

    function codeOf(record, block) {
      if (!tipText(block.field)) return null;
      if (!tipOwn(record, block.field)) {
        note(
          `code|${block.field}`,
          `the tooltip code field "${block.field}" is not in the record; the block is left out.`,
        );
        return null;
      }
      const v = record[block.field];
      return typeof v === 'string' && v !== '' ? v : null;
    }

    const heads = (b) => inHead(b) && !hasParent(b);
    const headFirst = (blocks) => {
      const i = blocks.findIndex(heads);
      return i > 0 ? [blocks[i], ...blocks.slice(0, i), ...blocks.slice(i + 1)] : blocks;
    };
    function plainOf(content, withReason = true, form = 'pin') {
      const out = [content.label ?? ''];
      const read = (nodes, ctx) => {
        for (const { b, kids } of nodes) {
          const def = registry.get(b.type);
          if (!def) continue;
          try {
            const said = silent.has(b) ? '' : def.flatten(b, content.record, ctx);
            if (typeof said === 'string') out.push(said);
          } catch (e) {
            note(`flatten|${b.type}`, `a tooltip ${b.type} block could not be read out: ${e?.message ?? e}`);
          }
          read(kids, ctx);
        }
      };
      read(treeOf(headFirst(content.blocks)), flatCtx(content));
      if (content.more && (form === 'pin' || (form === 'hint' && content.more.on === 'hover')))
        read(treeOf(content.more.blocks), flatCtx(content, content.more.literal));
      if (withReason && content.reason) out.push(reasonWords(content));
      return out.filter((w) => w !== '').join(' ');
    }
    const stable = (v) => {
      if (Array.isArray(v)) return `[${v.map(stable).join(',')}]`;
      if (v !== null && typeof v === 'object')
        return `{${Object.keys(v)
          .sort()
          .map((k) => `${JSON.stringify(k)}:${stable(v[k])}`)
          .join(',')}}`;
      return JSON.stringify(v) ?? 'null';
    };
    const keyOf = (c) => {
      const { tip_index: _place, ...record } = c.record;
      return stable({
        name: String(c.rec.label ?? ''),
        label: c.label,
        reason: c.reason,
        prefix: c.prefix,
        literal: c.literal,
        labels: c.labels,
        icons: c.icons,
        record,
        blocks: c.blocks,
        more: c.more && { ...c.more },
        words: plainOf(c),
      });
    };
    const flatCtx = (content, literal = content.literal) => ({
      record: content.record,
      cls: CSS,
      labels: content.labels,
      words: (text) => wordsOf(content, text, literal),
      plain: (text) => env.markdown.plain(markdownOf(content, text, literal), { notes: false }),
    });
    const reasonWords = (content) =>
      !content.reason
        ? ''
        : content.blocks.length || content.prefix
          ? `${content.labels.not_available} ${content.reason}`
          : content.reason;
    const headName = (content, b) => {
      const def = registry.get(b.type);
      if (def?.name_field) return wordsOf(content, b[def.name_field]);
      try {
        const said = def?.flatten(b, content.record, flatCtx(content));
        return typeof said === 'string' ? said : '';
      } catch {
        return '';
      }
    };
    const titleOf = (content) => {
      const t = content.blocks.find(heads);
      return t ? headName(content, t) : '';
    };
    const silent = new WeakSet();
    const quiet = (b) => {
      const field = registry.get(b.type)?.name_field;
      const copy = field ? { ...b, [field]: '' } : { ...b };
      if (!field) silent.add(copy);
      return copy;
    };
    const hostInfo = () => ({ reason: 'host', by: 'host', via: null });
    const goneInfo = () => ({ reason: 'gone', by: 'data', via: null });
    const cut = (text) => (text.length > CUT ? `${text.slice(0, CUT)}…` : text);
    const HINT_HOLDS = ['leave', 'blur', 'outside'];
    const HINT_VIA = ['pointer', 'focus', 'tap', 'key'];
    const hintWhy = (why, pointer) => {
      const by = why.by ?? 'reader';
      let via = why.via ?? null;
      if (by === 'data') via = null;
      else if (by === 'host') via = 'command';
      else if (via === 'click') via = pointer === 'mouse' ? 'pointer' : 'tap';
      else if (!HINT_VIA.includes(via)) via = 'pointer';
      return { reason: why.reason, by, via };
    };

    const el = (doc, tag, className, text) => {
      const node = doc.createElement(tag);
      if (className) node.className = className;
      if (text !== undefined) node.textContent = text;
      return node;
    };
    const boxes = new WeakMap();
    function makePin(doc) {
      const pin = el(doc, 'div', `${CSS} ${CSS}-pin`);
      pin.setAttribute('role', 'dialog');
      pin.setAttribute('tabindex', '-1');
      pin.setAttribute('data-hc-keep', '');
      pin.setAttribute(`${ATTR_PREFIX}-box`, '');
      pin.hidden = true;
      return pin;
    }
    function freePin(doc) {
      const made = boxesOf(doc);
      const used = pageOf(doc).pins.map((p) => p.box);
      const free = made.pool.find((s) => !used.includes(s.box));
      if (free) {
        if (free.box.hasAttribute('data-leaving')) free.motion.flush();
        return free;
      }
      const box = makePin(doc);
      const slot = { box, motion: tipMotion(box) };
      made.pool.push(slot);
      return slot;
    }
    function pinLimit(doc) {
      const n = Number.parseInt(doc.documentElement.getAttribute(`${ATTR_PREFIX}-pins`), 10);
      return n >= PIN_LIMIT.min ? Math.min(n, PIN_LIMIT.max) : PIN_LIMIT.default;
    }
    function boxesOf(doc) {
      if (boxes.has(doc)) return boxes.get(doc);
      const hint = el(doc, 'div', CSS);
      hint.setAttribute('role', 'tooltip');
      hint.setAttribute('aria-hidden', 'true');
      hint.setAttribute('data-hc-keep', '');
      hint.hidden = true;
      const pin = makePin(doc);
      hint.setAttribute(`${ATTR_PREFIX}-box`, '');
      const live = el(doc, 'div', `${CSS}-live`);
      live.setAttribute('role', 'status');
      live.setAttribute('aria-live', 'polite');
      live.setAttribute('data-hc-keep', '');
      const view = doc.defaultView;
      const sizes =
        typeof view?.ResizeObserver === 'function'
          ? new view.ResizeObserver((entries) => {
              const page = pageOf(doc);
              page.hint?.place(true, true);
              for (const p of [...page.pins]) p.place();
              for (const { target } of entries) resizeLives(target);
            })
          : null;
      const made = {
        hint,
        pin,
        live,
        sizes,
        hintMotion: tipMotion(hint),
        pinMotion: tipMotion(pin),
        pool: [{ box: pin, motion: tipMotion(pin) }],
      };
      made.pool[0].motion = made.pinMotion;
      boxes.set(doc, made);
      return made;
    }
    function modeOf(anchor) {
      const read = (attr) => anchor.closest(`[${attr}]`)?.getAttribute(attr);
      const page = anchor.ownerDocument;
      const root = (attr) => page.documentElement.getAttribute(attr) ?? page.body?.getAttribute(attr);
      let mode = read('data-hc-mode') ?? (NAMES.standalone ? root('data-bs-theme') : 'light');
      if (mode !== 'light' && mode !== 'dark') {
        mode = anchor.ownerDocument.defaultView?.matchMedia?.('(prefers-color-scheme: dark)').matches
          ? 'dark'
          : 'light';
      }
      return mode;
    }
    function mountNear(box, anchor) {
      const doc = anchor.ownerDocument;
      const host = anchor.closest(MODAL) ?? doc.body;
      if (box.parentNode !== host) host.append(box);
      if (host !== doc.body && typeof box.showPopover === 'function') box.setAttribute('popover', 'manual');
      else if (box.hasAttribute('popover')) {
        drop(box);
        box.removeAttribute('popover');
      }
      copyMarks(box, anchor, false);
    }
    const ESCAPE_OWN =
      'input:not([type="checkbox"]):not([type="radio"]):not([type="button"]):not([type="submit"]):not([type="reset"]), textarea, select, [role="combobox"], [contenteditable]:not([contenteditable="false"])';
    function inModal(box, open, close, onKey, host) {
      const doc = box.ownerDocument;
      const View = doc.defaultView;
      if (!host || host === doc.body || host.localName === 'dialog' || !host.matches(MODAL)) return () => {};
      const keys = (e) => {
        if (e.key !== 'Escape' || e.isComposing || e.defaultPrevented || !open()) return;
        const at = doc.activeElement;
        if (box.contains(at) || at?.closest?.(ESCAPE_OWN)) return;
        onKey(e);
      };
      host.addEventListener('keydown', keys, true);
      const gone = () => {
        if (!open()) return;
        if (!host.isConnected || !host.matches(MODAL)) return close();
        const style = View?.getComputedStyle(host);
        if (style?.display === 'none' || style?.visibility === 'hidden') close();
      };
      const watch = typeof View?.MutationObserver === 'function' ? new View.MutationObserver(gone) : null;
      watch?.observe(host, { attributes: true, attributeFilter: ['class', 'style', 'aria-modal', 'hidden'] });
      watch?.observe(doc.body ?? doc.documentElement, { childList: true, subtree: true });
      return () => {
        host.removeEventListener('keydown', keys, true);
        watch?.disconnect();
      };
    }
    const tipMotion = (b) =>
      lifted(
        b,
        env.motion(b, {
          axis: () => (motionConfigs.get(b) ?? DEFAULT_MOTION).enter,
          side: () => MOTION_SIDES[b.dataset.side] ?? 'top',
          exit: 'none',
        }),
      );
    const LEAVING = 'data-leaving';
    function lifted(box, shows) {
      let ending = null;
      return {
        flush: () => ending?.(),
        set: (open) => {
          box.removeAttribute(LEAVING);
          if (open) {
            (shows.quiet ?? shows.set)(true);
            lift(box);
          } else {
            drop(box);
            (shows.quiet ?? shows.set)(false);
          }
        },
        enter: (growFrom = null, glideFrom = null, wasHidden = true) => {
          if (box.hidden || box.style.visibility === 'hidden') return;
          const cfg = motionConfigs.get(box) ?? DEFAULT_MOTION;
          const side = box.dataset.side || 'below';
          const toRect = growFrom || glideFrom ? box.getBoundingClientRect() : null;
          const spec = (core) => {
            const envInfo = { ...core, box };
            return growFrom
              ? growSpec(cfg, side, growFrom, toRect, envInfo)
              : glideFrom
                ? glideSpec(cfg, side, glideFrom, toRect, wasHidden, envInfo)
                : enterSpec(cfg, side, envInfo);
          };
          shows.enter?.(spec);
        },
        leave: (cfg, side, onDone) => {
          if (box.hidden) {
            onDone();
            return;
          }
          const spec = (core) => exitSpec(cfg, side, { ...core, box });
          if (typeof shows.leave !== 'function') {
            (shows.quiet ?? shows.set)(false);
            onDone();
            return;
          }
          let ended = false;
          const end = () => {
            if (ended) return;
            ended = true;
            box.removeAttribute(LEAVING);
            onDone();
          };
          ending = end;
          shows.leave(spec, end);
          if (!ended) {
            box.setAttribute(LEAVING, '');
            box.hidden = true;
          }
        },
      };
    }
    const isLifted = (box) => typeof box.showPopover === 'function' && box.matches(':popover-open');
    function lift(box) {
      if (!box.hasAttribute('popover') || !box.isConnected || isLifted(box)) return;
      try {
        box.showPopover();
      } catch {
        box.removeAttribute('popover');
      }
    }
    function drop(box) {
      if (isLifted(box)) box.hidePopover();
    }
    const cssProp = (el, k) => el.ownerDocument.defaultView?.getComputedStyle(el).getPropertyValue(k).trim() ?? '';
    const MOTION_SIDES = { above: 'bottom', below: 'top', left: 'right', right: 'left', sheet: 'bottom' };
    const MOTION_DIRS = {
      above: { dx: 0, dy: -1, origin: '50% 100%' },
      below: { dx: 0, dy: 1, origin: '50% 0%' },
      left: { dx: -1, dy: 0, origin: '100% 50%' },
      right: { dx: 1, dy: 0, origin: '0% 50%' },
      sheet: { dx: 0, dy: -1, origin: '50% 100%' },
    };
    const GLIDE_GRACE = Math.max(0, ...Object.values(MOTION_MOVE).map((row) => row.grace));
    const round3 = (n) => Math.round(n * 1000) / 1000;
    function shadowReach(box, edge) {
      const shadow = box?.ownerDocument.defaultView.getComputedStyle(box).boxShadow ?? 'none';
      let reach = 0;
      for (const one of shadow.replace(/\w+\([^)]*\)/g, '').split(',')) {
        const px = one.match(/-?[\d.]+(?=px)/g)?.map(Number) ?? [];
        if (px.length < 2 || /\binset\b/.test(one)) continue;
        const [x, y, blur = 0, spread = 0] = px;
        reach = Math.max(reach, [-y, x, y, -x][edge] + blur + spread);
      }
      return reach;
    }
    function framesPlan(spec, side, envInfo) {
      const d = MOTION_DIRS[side] ?? { dx: 0, dy: 0, origin: '50% 50%' };
      const upright = d.dx === 0;
      const view = envInfo.box?.ownerDocument.defaultView;
      const rtl = Boolean(view) && view.getComputedStyle(envInfo.box).direction === 'rtl';
      const sign = d.dy || -d.dx || 1;
      const turnSign = upright && rtl ? -sign : sign;
      const used = new Set(spec.frames.flatMap((f) => Object.keys(f)).filter((k) => k in MOTION_REST));
      const scaled = used.has('scale') || used.has('scale_along') || used.has('scale_across');
      const farSide = upright ? (d.dy < 0 ? 0 : 2) : d.dx > 0 ? 1 : 3;
      const reach = used.has('reveal') ? shadowReach(envInfo.box, farSide) : 0;
      const [ox, oy] = d.origin.split(' ');
      const origins = {
        near: d.origin,
        centre: '50% 50%',
        corner: upright ? `${rtl ? '100%' : '0%'} ${oy}` : `${ox} 0%`,
      };
      const origin = MOTION_ORIGINS.includes(spec.origin) ? origins[spec.origin] : d.origin;
      const opacities = spec.frames.map((f) => f.opacity ?? MOTION_REST.opacity);
      if (!envInfo.travel && opacities.every((o) => o === opacities[0]))
        return { frames: [{ opacity: 0 }, { opacity: 1 }], origin };
      const frames = spec.frames.map((row) => {
        const f = { ...MOTION_REST, ...row };
        const frame = {};
        if ('offset' in row) frame.offset = row.offset;
        if (row.easing) frame.easing = envInfo.ease(row.easing, MOTION_CURVES[row.easing]);
        if (used.has('opacity') || !envInfo.travel) frame.opacity = f.opacity;
        if (!envInfo.travel) return frame;
        const t = [];
        if (used.has('fold')) t.push(`perspective(${MOTION_PERSPECTIVE}px)`);
        if (used.has('travel')) t.push(`translate(${round3(-d.dx * f.travel)}px, ${round3(-d.dy * f.travel)}px)`);
        if (used.has('turn')) t.push(`rotate(${round3(turnSign * f.turn)}deg)`);
        if (used.has('fold')) t.push(`${upright ? 'rotateX' : 'rotateY'}(${round3(-sign * f.fold)}deg)`);
        if (scaled) {
          const along = f.scale * f.scale_along;
          const across = f.scale * f.scale_across;
          t.push(`scale(${round3(upright ? across : along)}, ${round3(upright ? along : across)})`);
        }
        if (t.length) frame.transform = t.join(' ');
        if (used.has('reveal')) {
          const inset = ['-100vmax', '-100vmax', '-100vmax', '-100vmax'];
          const cut = `${round3((1 - f.reveal) * 100)}%`;
          inset[farSide] = reach ? `calc(${cut} - ${round3(f.reveal * reach)}px)` : cut;
          frame.clipPath = `inset(${inset.join(' ')})`;
        }
        if (used.has('blur')) frame.filter = `blur(${round3(f.blur)}px)`;
        return frame;
      });
      return { frames, origin };
    }
    function awayFrame(dx, dy, travel, scale) {
      const parts = [];
      if (travel) {
        if (dx) parts.push(`translateX(${-dx * travel}px)`);
        if (dy) parts.push(`translateY(${-dy * travel}px)`);
      }
      if (scale !== 1) parts.push(`scale(${scale})`);
      return { opacity: 0, transform: parts.length ? parts.join(' ') : 'none' };
    }
    const timed = (row, cfg, envInfo) => ({
      duration: envInfo.duration(row.tier, row.ms) * (MOTION_SPEEDS[cfg.speed] ?? 1),
      easing: envInfo.ease(row.ease, MOTION_CURVES[row.ease]),
    });
    const reducedFade = (frames) => ({
      frames,
      duration: MOTION_REDUCED.ms,
      easing: MOTION_REDUCED.ease,
      origin: null,
    });
    function enterSpec(cfg, side, envInfo) {
      const spec = MOTION_ENTER[cfg.enter];
      if (!spec) return null;
      if (envInfo.reduced) return reducedFade([{ opacity: 0 }, { opacity: 1 }]);
      if (spec.frames) return { ...framesPlan(spec, side, envInfo), ...timed(spec, cfg, envInfo) };
      const d = MOTION_DIRS[side] ?? { dx: 0, dy: 0, origin: '50% 50%' };
      const travel = envInfo.travel ? spec.travel : 0;
      const scale = envInfo.travel ? spec.scale : 1;
      return {
        frames: [awayFrame(d.dx, d.dy, travel, scale), { opacity: 1, transform: 'none' }],
        ...timed(spec, cfg, envInfo),
        origin: d.origin,
      };
    }
    function exitSpec(cfg, side, envInfo) {
      const rule = MOTION_EXIT[cfg.exit];
      if (!rule) return null;
      if (envInfo.reduced)
        return rule.follows_enter && !MOTION_ENTER[cfg.enter] ? null : reducedFade([{ opacity: 1 }, { opacity: 0 }]);
      if (!rule.follows_enter)
        return { frames: [{ opacity: 1 }, { opacity: 0 }], ...timed(rule, cfg, envInfo), origin: null };
      const plan = enterSpec(cfg, side, envInfo);
      return plan ? { ...plan, duration: plan.duration * rule.ratio, direction: 'reverse' } : null;
    }
    function glideSpec(cfg, side, fromRect, toRect, wasHidden, envInfo) {
      const spec = MOTION_MOVE[cfg.move];
      if (envInfo.reduced || !envInfo.travel || !spec) return enterSpec(cfg, side, envInfo);
      const dx = fromRect.left - toRect.left;
      const dy = fromRect.top - toRect.top;
      if (Math.abs(dx) < 0.5 && Math.abs(dy) < 0.5) return wasHidden ? enterSpec(cfg, side, envInfo) : null;
      return {
        frames: [
          { transform: `translate(${Math.round(dx * 10) / 10}px, ${Math.round(dy * 10) / 10}px)` },
          { transform: 'none' },
        ],
        ...timed(spec, cfg, envInfo),
        origin: '0% 0%',
      };
    }
    function growSpec(cfg, side, fromRect, toRect, envInfo) {
      if (!MOTION_ENTER[cfg.enter]) return null;
      if (envInfo.reduced || !envInfo.size || !toRect.width || !toRect.height) return enterSpec(cfg, side, envInfo);
      const move = `translate(${round3(fromRect.left - toRect.left)}px, ${round3(fromRect.top - toRect.top)}px)`;
      const size = `scale(${round3(fromRect.width / toRect.width)}, ${round3(fromRect.height / toRect.height)})`;
      return {
        frames: [{ transform: `${move} ${size}` }, { transform: 'none' }],
        ...timed(MOTION_GROW, cfg, envInfo),
        origin: '0% 0%',
      };
    }
    function gapOf(box) {
      const raw = cssProp(box, `${PRIV}-gap-px`);
      return readGap(raw) ?? GAP;
    }
    const THEME_KEYS = [
      ...THEME.base,
      ...Object.entries(THEME.blocks).flatMap(([block, list]) => list.map((suffix) => `${block}-${suffix}`)),
    ];
    const BLOCK_KEYS = THEME_KEYS.filter((key) => !THEME.base.includes(key));
    const CARRIED = [
      ...new Set([
        ...'bg ink line radius shadow code-bg size font max-width pin-width motion cue more-max-height'.split(' '),
        ...THEME_KEYS,
      ]),
    ];
    function declaredAt(anchor, above, keys, { stop = null, inline = false } = {}) {
      const found = new Map();
      const view = anchor.ownerDocument.defaultView;
      if ((above && !above.contains(anchor)) || typeof view?.getComputedStyle !== 'function') return found;
      const at = view.getComputedStyle(anchor);
      const over = above ? view.getComputedStyle(above) : null;
      const span = [];
      if (stop) {
        for (const step of walk(anchor)) {
          span.push(step);
          if (step.node === stop) break;
        }
      }
      const named = new Set(span.flatMap(({ attr }) => (attr(SET_ATTR) ?? '').split(/\s+/)));
      for (const key of keys) {
        const prop = `--hc-tip-${key}`;
        const value = at.getPropertyValue(prop).trim();
        const outer = over?.getPropertyValue(prop).trim() ?? '';
        const here = named.has(key) || (inline && span.some(({ node }) => node.style?.getPropertyValue(prop).trim()));
        if (value !== outer || (here && value !== '')) found.set(prop, value || 'initial');
      }
      return found;
    }
    function copyMarks(box, anchor, flip = true) {
      for (const mark of MARKS) {
        const from = anchor.closest(`[${mark}]`);
        if (from) box.setAttribute(mark, from.getAttribute(mark));
        else box.removeAttribute(mark);
      }
      const next = modeOf(anchor);
      if (!NAMES.standalone) box.setAttribute('data-hc-mode', next);
      classed(box, anchor);
      dress(box, anchor, next);
      motionConfigs.set(box, motionAt(anchor, box));
      if (box.dataset.arrow) arrowFill(box, box.dataset.arrow);
      const was = modes.get(box);
      modes.set(box, next);
      anchors.set(box, anchor);
      if (flip && was && was !== next) flipLives(box, next);
    }
    function say(doc, words, near = null) {
      const { live } = boxesOf(doc);
      const host = near?.closest?.(MODAL) ?? doc.body;
      if (live.parentNode !== host) host.append(live);
      live.textContent = '';
      setTimeout(() => {
        live.textContent = words;
      }, 50);
    }
    function place(
      box,
      anchor,
      side,
      x = null,
      beside = null,
      line = null,
      isPin = false,
      placement = 'auto',
      join = 'arrow',
      item = null,
      keep = null,
    ) {
      const asked = typeof join === 'boolean' ? (join ? 'arrow' : 'none') : join;
      const row = SHAPE_PARTS[box.dataset.shape ?? SHAPES[0]];
      const kind = row.narrow[JOIN_PARTS[asked].drawn_by] ?? asked;
      const isLine = OVERLAY_JOINS.includes(kind);
      const baseGap = gapOf(box);
      const scrolled = scrollerOf(box).scrollTop;
      if (!keep) uncap(box);
      const setReach = (px) => {
        const reach = px === GAP ? '' : `${px}px`;
        if (box.style.getPropertyValue('--hc-i-tip-reach') !== reach) {
          if (reach) box.style.setProperty('--hc-i-tip-reach', reach);
          else box.style.removeProperty('--hc-i-tip-reach');
        }
      };
      setReach(baseGap);
      const clip = isPin && isLine ? scrollClip(anchor) : null;
      if (clip?.gone) {
        box.style.visibility = 'hidden';
        clearOverlay(box);
        return false;
      }
      const activeClip = clip && !clip.gone ? clip : null;
      const draw = (reach) => {
        if (!keep || keep.gone || activeClip) uncap(box);
        const put = (clipped) => {
          const at = placeBox(box, anchor, side, x, beside, line, isPin, placement, reach, baseGap, item, clipped);
          if (at) holdBeside(box);
          return at;
        };
        let to = put(activeClip);
        if (to && keep && !keep.gone && !activeClip) {
          keepSpot(box, anchor, keep, item, line);
          roomForButtons(box);
          if (isPin && (box.dataset.cap || clashes(box))) {
            keep.gone = true;
            uncap(box);
            to = put(null);
          }
        }
        return to;
      };
      const settle = (to) => {
        const moved = isPin && dodge(box);
        if (to) roomForButtons(box);
        shapeAt(box, moved ? null : to, x !== null && !isPin ? x : null);
        return moved;
      };
      const standOut = (word, size = null) => {
        const by = JOIN_PARTS[word].drawn_by;
        const px = (by === 'box' ? arrowOutOf(size) : JOIN_PARTS[word].room) + (by === 'gap' ? row.out : 0);
        return { push: px, reach: baseGap + (by === 'box' ? 0 : px) };
      };
      const aim = aimOf(box, anchor, item);
      const tryArrow = (word, quiet) => {
        const size = arrowSizeOf(box, quiet);
        const out = standOut(word, size);
        setReach(out.reach);
        const to = draw(out.push);
        const moved = settle(to);
        if (point(box, !moved ? to : null, aim, size)) return true;
        settle(draw(0));
        return false;
      };
      const tryLine = (word, quiet) => {
        const out = standOut(word);
        const to = draw(out.push);
        settle(to);
        if (!canDrawLine(box, anchor, item, line, activeClip, word)) return false;
        clearArrow(box);
        setReach(out.reach);
        openOverlay(box, anchor, item, line, word, isPin, joinSizeOf(box, word, quiet));
        return true;
      };
      const bare = (word) => {
        clearOverlay(box);
        clearArrow(box);
        const out = standOut(word);
        setReach(out.reach);
        settle(draw(out.push));
      };
      const attempt = (word, quiet) => {
        const by = JOIN_PARTS[word].drawn_by;
        if (by === 'overlay') return tryLine(word, quiet);
        if (by === 'box') return tryArrow(word, quiet);
        bare(word);
        return true;
      };
      if (JOIN_PARTS[kind].drawn_by === 'gap') {
        if (asked === kind) joinSizeOf(box, kind);
        bare(kind);
      } else {
        if (!isLine) clearOverlay(box);
        if (!attempt(kind, false)) {
          for (const next of row.fall[JOIN_PARTS[kind].drawn_by] ?? []) {
            if (box.style.visibility === 'hidden') {
              clearOverlay(box);
              break;
            }
            if (JOIN_PARTS[next].drawn_by !== 'overlay') clearOverlay(box);
            if (attempt(next, true)) break;
          }
        }
      }
      if (box.dataset.cap && scrollerOf(box).scrollTop !== scrolled) scrollerOf(box).scrollTop = scrolled;
      return !!activeClip;
    }
    function olderPins(box) {
      const { pins } = pageOf(box.ownerDocument);
      const mine = Math.max(
        0,
        pins.findIndex((p) => p.box === box),
      );
      const out = [];
      for (const p of pins.slice(0, mine)) {
        const left = Number.parseFloat(p.box.style.left);
        const top = Number.parseFloat(p.box.style.top);
        const gone = !p.floats() || p.box.hidden || p.box.style.visibility === 'hidden';
        if (gone || Number.isNaN(left) || Number.isNaN(top)) continue;
        out.push({ left, top, right: left + p.box.offsetWidth, bottom: top + p.box.offsetHeight });
      }
      return out;
    }
    function clashes(box) {
      const left = Number.parseFloat(box.style.left);
      const top = Number.parseFloat(box.style.top);
      const [w, h] = [box.offsetWidth, box.offsetHeight];
      return olderPins(box).some((o) => left < o.right && o.left < left + w && top < o.bottom && o.top < top + h);
    }
    function dodge(box) {
      const doc = box.ownerDocument;
      const { pins } = pageOf(doc);
      const at = pins.findIndex((p) => p.box === box);
      const older = pins
        .slice(0, at)
        .filter((p) => p.floats() && p.box.style.visibility !== 'hidden')
        .map((p) => p.box.getBoundingClientRect());
      const [w, h] = [box.offsetWidth, box.offsetHeight];
      const hits = (l, t) => older.some((o) => l < o.right && o.left < l + w && t < o.bottom && o.top < t + h);
      const left = Number.parseFloat(box.style.left);
      const top = Number.parseFloat(box.style.top);
      if (Number.isNaN(left) || !hits(left, top)) return false;
      const { clientWidth: vw, clientHeight: vh } = doc.documentElement;
      const more = slotRoom(box);
      const rtl = more > 0 && doc.defaultView.getComputedStyle(box).direction === 'rtl';
      const [startRoom, endRoom] = rtl ? [4 + more, 4] : [4, 4 + more];
      const spot = older
        .flatMap((o) => [
          [left, o.bottom + GAP],
          [o.right + GAP, top],
          [left, o.top - h - GAP],
        ])
        .find(([l, t]) => l >= startRoom && t >= 4 + more && l + w <= vw - endRoom && t + h <= vh - 4 && !hits(l, t));
      if (!spot) return false;
      box.style.left = `${Math.round(spot[0])}px`;
      box.style.top = `${Math.round(spot[1])}px`;
      box.removeAttribute('data-arrow');
      return true;
    }
    const EDGE = { below: 'top', above: 'bottom', right: 'left', left: 'right' };
    const AT = '--hc-i-tip-arrow-at';
    const SIZE = '--hc-i-tip-arrow-size';
    const BASE = 12;
    function joinSizeOf(box, kind, quiet = false) {
      const size = SETTINGS.join_size.by[kind]?.size ?? null;
      const raw = cssProp(box, `${PRIV}-join-size`);
      return raw === '' ? size : (dependentSize('join_size', kind, raw, quiet) ?? size);
    }
    const arrowSizeOf = (box, quiet = false) => joinSizeOf(box, 'arrow', quiet);
    const SHAPE_MARKS = [...new Set(Object.values(SHAPE_PARTS).flatMap((row) => row.marks))];
    function clearShapeMarks(box) {
      for (const mark of SHAPE_MARKS) delete box.dataset[mark];
    }
    const SHAPE_MARK_HOOKS = {
      cut: (box, to, x) => {
        const side = box.dataset.side;
        if (!to || !EDGE[side]) return {};
        const left = Number.parseFloat(box.style.left) || 0;
        const top = Number.parseFloat(box.style.top) || 0;
        const across = side === 'above' || side === 'below';
        const mid = across ? (x ?? (to.l + to.r) / 2) : (to.t + to.b) / 2;
        const near = mid < (across ? left + box.offsetWidth / 2 : top + box.offsetHeight / 2) ? 0 : 1;
        return {
          cut: { below: ['tl', 'tr'], above: ['bl', 'br'], right: ['tl', 'bl'], left: ['tr', 'br'] }[side][near],
        };
      },
      edge: (box, to) => {
        const side = box.dataset.side;
        const rtl = box.ownerDocument.defaultView.getComputedStyle(box).direction === 'rtl';
        return to && (side === 'right' ? !rtl : side === 'left' && rtl) ? { face: 'start' } : {};
      },
    };
    function shapeAt(box, to, x) {
      const want = SHAPE_MARK_HOOKS[box.dataset.shape]?.(box, to, x) ?? {};
      for (const mark of SHAPE_MARKS) {
        if (want[mark] && box.dataset[mark] !== want[mark]) box.dataset[mark] = want[mark];
        else if (!want[mark] && box.dataset[mark]) delete box.dataset[mark];
      }
    }
    const arrowOutOf = (size) => (size === 8 ? JOIN_PARTS.arrow.room : Math.floor(size * Math.SQRT1_2));
    const arrowBaseOf = (size) => (size === 8 ? BASE : Math.ceil(size * Math.SQRT2));
    function clearArrow(box) {
      if (box.hasAttribute('data-arrow')) box.removeAttribute('data-arrow');
      if (box.style.getPropertyValue(AT)) box.style.removeProperty(AT);
      arrowFill(box, null);
    }
    function canDrawLine(box, anchor, item, line, clip, word) {
      if (box.style.visibility === 'hidden' || box.dataset.side === 'sheet' || box.dataset.side === 'in') return false;
      if (box.dataset.cap) return false;
      const from = clip ? clip.rect : (aimAt(item, anchor, line) ?? anchor.getBoundingClientRect());
      const left = Number.parseFloat(box.style.left);
      const top = Number.parseFloat(box.style.top);
      if (Number.isNaN(left) || Number.isNaN(top)) return false;
      const dx = Math.max(left - from.right, from.left - (left + box.offsetWidth), 0);
      const dy = Math.max(top - from.bottom, from.top - (top + box.offsetHeight), 0);
      return Math.hypot(dx, dy) >= JOIN_PARTS[word].least_gap;
    }
    const solid = (colour) => {
      const alpha = /^rgba\(.*,\s*([\d.]+)\)$/.exec(colour) ?? /\/\s*([\d.]+)(%?)\)$/.exec(colour);
      return alpha ? Number.parseFloat(alpha[1]) / (alpha[2] ? 100 : 1) >= 1 : colour !== 'transparent';
    };
    function point(box, to, aim, size) {
      if (box.style.visibility === 'hidden') return !!box.dataset.arrow;
      const edge = to && EDGE[box.dataset.side];
      const view = box.ownerDocument.defaultView;
      const style = view.getComputedStyle(box);
      const outPx = arrowOutOf(size);
      const basePx = arrowBaseOf(size);
      if (edge && box.dataset.arrow !== edge) box.dataset.arrow = edge;
      const across = edge === 'top' || edge === 'bottom';
      const len = across ? box.offsetWidth : box.offsetHeight;
      const round = (name) => Math.min(Number.parseFloat(style[name]) || 0, box.offsetWidth / 2, box.offsetHeight / 2);
      const corner = edge
        ? Math.max(
            ...{
              top: ['borderTopLeftRadius', 'borderTopRightRadius'],
              bottom: ['borderBottomLeftRadius', 'borderBottomRightRadius'],
              left: ['borderTopLeftRadius', 'borderBottomLeftRadius'],
              right: ['borderTopRightRadius', 'borderBottomRightRadius'],
            }[edge].map(round),
          )
        : 0;
      const left = Number.parseFloat(box.style.left) || 0;
      const top = Number.parseFloat(box.style.top) || 0;
      const gap = !edge
        ? 0
        : {
            top: top - to.b,
            bottom: to.t - (top + box.offsetHeight),
            left: left - to.r,
            right: to.l - (left + box.offsetWidth),
          }[edge];
      const bridge = Math.max(0, -Number.parseFloat(view.getComputedStyle(box, '::before').right) || 0);
      const sc = scrollerOf(box);
      const tall =
        box.offsetHeight >= Number.parseFloat(style.maxHeight) - 1 ||
        (sc !== box && sc.scrollHeight > sc.clientHeight + 1);
      const slot = box.querySelector(`:scope > .${CSS}-buttons`);
      const out = slot ? Math.max(0, slot.offsetLeft + slot.offsetWidth - box.clientWidth, -slot.offsetLeft) : 0;
      const wide =
        sc !== box
          ? sc.scrollWidth > sc.clientWidth + 1
          : box.scrollWidth > box.clientWidth + Math.max(out, bridge) + 1;
      const none =
        !edge || len - corner * 2 < basePx || gap < outPx - 0.5 || !solid(style.backgroundColor) || tall || wide;
      if (none) {
        clearArrow(box);
        return false;
      }
      const line = box.clientTop;
      const near = corner + basePx / 2;
      const from = across ? left : top;
      const [lo, hi] = across ? [to.l, to.r] : [to.t, to.b];
      const [from0, from1] = [Math.max(lo, from), Math.min(hi, from + len)];
      const anchored = aim && aim.word !== 'center' && !(aim.word === 'auto' && !aim.entry);
      const middle = from0 <= from1 ? (from0 + from1) / 2 : (lo + hi) / 2;
      const aimed = anchored ? aimAlong(aim.word, lo, hi, across && aim.rtl, aim.entry?.[across ? 0 : 1]) : middle;
      const along = Math.max(near, Math.min(len - near, aimed - from)) - line - size / 2;
      const at = `${along}px`;
      if (box.style.getPropertyValue(AT) !== at) box.style.setProperty(AT, at);
      const px = size === 8 ? '' : `${size}px`;
      if (box.style.getPropertyValue(SIZE) !== px) {
        if (px) box.style.setProperty(SIZE, px);
        else box.style.removeProperty(SIZE);
      }
      arrowFill(box, edge);
      return true;
    }
    const BAND = `:scope > .${CSS}-heading:first-child, :scope > .${CSS}-buttons + .${CSS}-heading, :scope > .${CSS}-scroll > .${CSS}-heading:first-child`;
    function arrowFill(box, edge) {
      const FILL = `${PRIV}-arrow-fill`;
      const band = edge === 'top' && box.dataset.buttons !== 'row' ? box.querySelector(BAND) : null;
      const style = band ? box.ownerDocument.defaultView.getComputedStyle(band) : null;
      const fill =
        style && Number.parseFloat(style.getPropertyValue(`${PRIV}-bleed`)) >= 1 && solid(style.backgroundColor)
          ? style.backgroundColor
          : '';
      if (box.style.getPropertyValue(FILL) !== fill) {
        if (fill) box.style.setProperty(FILL, fill);
        else box.style.removeProperty(FILL);
      }
    }
    function spotOf(box, anchor, item, line, how) {
      const r = aimAt(item, anchor, line) ?? anchor.getBoundingClientRect();
      const left = Number.parseFloat(box.style.left);
      const top = Number.parseFloat(box.style.top);
      if (Number.isNaN(left) || Number.isNaN(top) || !box.dataset.side || box.dataset.side === 'sheet') return null;
      return {
        how,
        side: box.dataset.side,
        rtl: box.ownerDocument.defaultView.getComputedStyle(anchor).direction === 'rtl',
        dx: left - r.left,
        dy: top - r.top,
        w: box.offsetWidth,
        h: box.offsetHeight,
      };
    }
    function keepSpot(box, anchor, was, item, line) {
      const doc = box.ownerDocument;
      const vw = doc.documentElement.clientWidth;
      const vh = doc.documentElement.clientHeight;
      const r = aimAt(item, anchor, line) ?? anchor.getBoundingClientRect();
      const at = scrollerOf(box).scrollTop;
      uncap(box);
      const w = box.offsetWidth;
      let h = box.offsetHeight;
      const { side } = was;
      const start = { left: r.left + was.dx, top: r.top + was.dy };
      const atEnd = side === 'left' || (was.rtl && side !== 'right');
      let left = atEnd ? start.left + was.w - w : start.left;
      const bottom = start.top + was.h;
      const room = Math.min(side === 'above' ? bottom - 4 : vh - 4 - start.top, vh - 8);
      if (tooTall(box, room)) {
        h = Math.max(Math.min(h, room), 0);
        capAt(box, h);
      }
      let top = side === 'above' ? bottom - h : start.top;
      if (w !== was.w || h !== was.h) was.drawn = true;
      Object.assign(was, { dx: left - r.left, dy: top - r.top, w, h });
      left = Math.max(4, Math.min(left, vw - w - 4));
      top = Math.max(4, Math.min(top, vh - h - 4));
      box.dataset.side = side;
      box.style.left = `${Math.round(left)}px`;
      box.style.top = `${Math.round(top)}px`;
      if (box.dataset.cap) scrollerOf(box).scrollTop = at;
    }
    function uncap(box) {
      if (box.dataset.narrow) {
        delete box.dataset.narrow;
        box.style.maxWidth = '';
      }
      if (!box.dataset.cap) return;
      delete box.dataset.cap;
      for (const at of new Set([box, scrollerOf(box)])) {
        at.style.maxHeight = '';
        at.style.overflowY = '';
      }
    }
    function overEdge(box) {
      const view = box.ownerDocument.defaultView;
      return Number.parseFloat(view.getComputedStyle(box).getPropertyValue(`${PRIV}-buttons-offset`)) < 0;
    }
    function slotRoom(box) {
      const side = box.dataset.side;
      if (!side || side === 'sheet' || side === 'in' || !box.querySelector(`:scope > .${CSS}-buttons`)) return 0;
      const view = box.ownerDocument.defaultView;
      const off = Number.parseFloat(view.getComputedStyle(box).getPropertyValue(`${PRIV}-buttons-offset`));
      return off < 0 ? -off : 0;
    }
    function roomForButtons(box) {
      const more = slotRoom(box);
      if (!more) return;
      const off = -more;
      const side = box.dataset.side;
      const view = box.ownerDocument.defaultView;
      const vw = box.ownerDocument.documentElement.clientWidth;
      const left = Number.parseFloat(box.style.left) || 0;
      const top = Number.parseFloat(box.style.top) || 0;
      const rtl = view.getComputedStyle(box).direction === 'rtl';
      const nextTop = Math.max(top, 4 - off);
      const above = side === 'above' && nextTop > top ? top + box.offsetHeight : null;
      const w = box.offsetWidth;
      const nextLeft = rtl
        ? Math.min(Math.max(left, 4 - off), Math.max(4, vw - w - 4))
        : Math.max(Math.min(left, vw - w - 4 + off), 4);
      if (nextTop !== top) box.style.top = `${Math.round(nextTop)}px`;
      if (nextLeft !== left) box.style.left = `${Math.round(nextLeft)}px`;
      const vh = box.ownerDocument.documentElement.clientHeight;
      if (above !== null) capAt(box, above - nextTop);
      else if (nextTop > top && nextTop + box.offsetHeight > vh - 4) capAt(box, vh - 4 - nextTop);
    }
    const scrollerOf = (box) => box.querySelector(`:scope > .${CSS}-scroll`) ?? box;
    function capAt(box, h) {
      const at = scrollerOf(box);
      const around = at === box ? 0 : box.offsetHeight - at.offsetHeight;
      at.style.maxHeight = `${Math.max(Math.floor(h - around), 0)}px`;
      at.style.overflowY = 'auto';
      box.dataset.cap = 'true';
    }
    function holdBeside(box) {
      if (box.dataset.side !== 'left' && box.dataset.side !== 'right') return;
      const most = box.ownerDocument.documentElement.clientHeight - 8;
      if (tooTall(box, most)) capAt(box, most);
    }
    function tooTall(box, room) {
      const at = scrollerOf(box);
      const cut = at !== box && !box.classList.contains(`${CSS}-pin`) && at.scrollHeight > at.clientHeight + 1;
      return box.offsetHeight > room || cut;
    }
    const MIN_CAP = 48;
    function upOrCap(box, top, bottom, g, vh, h) {
      if (top - h - g >= 4) return { top: top - h - g, h, side: 'above' };
      const below = vh - 4 - (bottom + g);
      const above = top - g - 4;
      const room = Math.max(below, above);
      if (room < MIN_CAP) return { top: top - h - g, h, side: 'above' };
      capAt(box, room);
      const capped = box.offsetHeight;
      return below >= above
        ? { top: bottom + g, h: capped, side: 'below' }
        : { top: top - g - capped, h: capped, side: 'above' };
    }
    function placeBox(
      box,
      anchor,
      side,
      x,
      beside,
      line,
      isPin,
      placement,
      grow,
      baseGap = GAP,
      item = null,
      clip = null,
    ) {
      const g = baseGap + grow;
      const doc = anchor.ownerDocument;
      const whole = clip ? clip.rect : anchor.getBoundingClientRect();
      const r = clip ? clip.rect : (aimAt(item, anchor, line) ?? whole);
      const vw = doc.documentElement.clientWidth;
      const vh = doc.documentElement.clientHeight;
      const probe = line && x !== null ? line : anchor;
      const pr = clip ? clip.rect : probe === anchor ? whole : probe.getBoundingClientRect();
      const away =
        !probe.isConnected ||
        !probe.getClientRects().length ||
        doc.defaultView?.getComputedStyle(probe).visibility === 'hidden' ||
        (!clip && (pr.bottom < 0 || pr.top > vh || pr.right < 0 || pr.left > vw));
      box.style.visibility = away ? 'hidden' : '';
      if (away) return;
      if (placement !== 'auto' && vw >= PHONE) {
        const hit = placeOn(box, anchor, placement, x, clip ? null : line, isPin, grow, baseGap, r);
        if (hit) return hit;
      }
      const w = box.offsetWidth;
      const h = box.offsetHeight;
      const part = beside?.getBoundingClientRect();
      const rtl = part && doc.defaultView?.getComputedStyle(beside).direction === 'rtl';
      const fitsRight = part && part.right + g + w <= vw - 4;
      const fitsLeft = part && part.left - g - w >= 4;
      const room = !part
        ? null
        : rtl
          ? fitsLeft
            ? 'left'
            : fitsRight
              ? 'right'
              : null
          : fitsRight
            ? 'right'
            : fitsLeft
              ? 'left'
              : null;
      if (isPin && !room && side !== 'right' && side !== 'left') {
        if (vw < 600) {
          box.dataset.side = 'sheet';
          box.style.left = '';
          box.style.top = '';
          return;
        }
        const row = line ? line.getBoundingClientRect() : r;
        const edge = part ?? row;
        const lone = !part && !line;
        const startRtl = lone && doc.defaultView?.getComputedStyle(anchor).direction === 'rtl';
        let left = lone ? (startRtl ? r.right - w : r.left) : rtl ? edge.left : edge.right - w;
        let top = row.bottom + g;
        let tall = h;
        box.dataset.side = 'below';
        if (top + h > vh - 4) {
          ({ top, h: tall, side: box.dataset.side } = upOrCap(box, row.top, row.bottom, g, vh, h));
        }
        left = Math.max(4, Math.min(left, vw - w - 4));
        top = Math.max(4, Math.min(top, vh - tall - 4));
        box.style.left = `${Math.round(left)}px`;
        box.style.top = `${Math.round(top)}px`;
        return { l: row.left, r: row.right, t: row.top, b: row.bottom };
      }
      if (line && !isPin && !room) {
        const row = line.getBoundingClientRect();
        const rtl = doc.defaultView?.getComputedStyle(line).direction === 'rtl';
        const gap = x === null ? g : baseGap + 8 + grow;
        const from = x === null ? (rtl ? r.left : r.right) : x;
        const ends = rtl ? from - gap - w : from + gap;
        const starts = rtl ? from + gap : from - gap - w;
        const fits = (at) => at >= 4 && at + w <= vw - 4;
        const at = fits(ends) ? ends : fits(starts) ? starts : null;
        if (at !== null) {
          box.dataset.side = at >= from ? 'right' : 'left';
          box.style.left = `${Math.round(at)}px`;
          box.style.top = `${Math.round(Math.max(4, Math.min(row.top, vh - h - 4)))}px`;
          return { l: from, r: from, t: row.top, b: row.bottom };
        }
      }
      const aside = side === 'right' || side === 'left';
      let left =
        side === 'right'
          ? r.right + g + 2
          : side === 'left'
            ? r.left - g - 2 - w
            : room === 'right'
              ? part.right + g
              : room === 'left'
                ? part.left - g - w
                : x === null
                  ? doc.defaultView?.getComputedStyle(anchor).direction === 'rtl'
                    ? r.right - w
                    : r.left
                  : x - w / 2;
      let top = aside ? r.top + (r.height - h) / 2 : room ? r.top : r.bottom + g;
      let tall = h;
      box.dataset.side = aside ? side : (room ?? 'below');
      if (!aside && !room && top + h > vh - 4) {
        ({ top, h: tall, side: box.dataset.side } = upOrCap(box, r.top, r.bottom, g, vh, h));
      }
      left = Math.max(4, Math.min(left, vw - w - 4));
      top = Math.max(4, Math.min(top, vh - tall - 4));
      box.style.left = `${Math.round(left)}px`;
      box.style.top = `${Math.round(top)}px`;
      return { l: x ?? r.left, r: x ?? r.right, t: r.top, b: r.bottom };
    }

    function placeOn(box, anchor, want, x, line, isPin, grow, baseGap = GAP, r = anchor.getBoundingClientRect()) {
      const doc = anchor.ownerDocument;
      const vw = doc.documentElement.clientWidth;
      const vh = doc.documentElement.clientHeight;
      const row = line ? line.getBoundingClientRect() : null;
      const at = isPin ? null : x;
      const t = row
        ? {
            left: at ?? (isPin ? row.left : r.left),
            right: at ?? (isPin ? row.right : r.right),
            top: row.top,
            bottom: row.bottom,
          }
        : r;
      const rtl = doc.defaultView?.getComputedStyle(line ?? anchor).direction === 'rtl';
      const swap = { left: 'right', right: 'left' };
      const first = rtl && swap[want] ? swap[want] : want;
      const opposite = { top: 'bottom', bottom: 'top', left: 'right', right: 'left' };
      const g = baseGap + grow;
      const gapX = at === null ? g + 2 : baseGap + 8 + grow;
      const older = isPin ? olderPins(box) : [];
      const sides = (w, h) => {
        const midX = (t.left + t.right) / 2 - w / 2;
        const midY = (t.top + t.bottom) / 2 - h / 2;
        const spots = {
          top: { left: midX, top: t.top - g - h, fits: t.top - g - h >= 4, side: 'above' },
          bottom: { left: midX, top: t.bottom + g, fits: t.bottom + g + h <= vh - 4, side: 'below' },
          left: { left: t.left - gapX - w, top: midY, fits: t.left - gapX - w >= 4, side: 'left' },
          right: { left: t.right + gapX, top: midY, fits: t.right + gapX + w <= vw - 4, side: 'right' },
        };
        const ends = rtl ? ['left', 'right'] : ['right', 'left'];
        const across = first === 'top' || first === 'bottom' ? ends : ['bottom', 'top'];
        return [[first, opposite[first]], across].map((names) =>
          names.map((name) => {
            const spot = spots[name];
            return {
              ...spot,
              left: Math.max(4, Math.min(spot.left, vw - w - 4)),
              top: Math.max(4, Math.min(spot.top, vh - h - 4)),
            };
          }),
        );
      };
      const over = (spot, w, h) =>
        older.some((o) => spot.left < o.right && o.left < spot.left + w && spot.top < o.bottom && o.top < spot.top + h);
      let ruled = false;
      const find = (every = false) => {
        const [w, h] = [box.offsetWidth, box.offsetHeight];
        ruled = false;
        for (const pair of sides(w, h)) {
          for (const spot of pair) {
            if (!spot.fits) continue;
            if (!over(spot, w, h)) return spot;
            ruled = true;
          }
          if (!ruled && !every) return null;
        }
        return null;
      };
      let spot = find();
      if (!spot && ruled) {
        const w = box.offsetWidth;
        const narrow = Math.max(Math.min(w, 160), Math.round(w * 0.6));
        if (narrow < w - 8) {
          box.style.maxWidth = `${narrow}px`;
          box.dataset.narrow = 'true';
          spot = find(true);
          if (!spot) uncap(box);
        }
      }
      if (!spot) return false;
      box.dataset.side = spot.side;
      box.style.left = `${Math.round(spot.left)}px`;
      box.style.top = `${Math.round(spot.top)}px`;
      return { l: t.left, r: t.right, t: t.top, b: t.bottom };
    }

    function room(box, open) {
      const doc = box.ownerDocument;
      const view = doc.defaultView;
      const page = doc.scrollingElement ?? doc.documentElement;
      let pad = doc.querySelector(`.${CSS}-room`);
      const at = (y) => {
        pad.style.top = `${Math.max(0, Math.round(y) - 1)}px`;
      };
      const reach = () => {
        let most = 0;
        for (const b of pad.owners) most = Math.max(most, b.offsetHeight);
        at(pad.base + most + gapOf(box));
      };
      if (!open) {
        pad?.owners?.delete(box);
        if (!pad || pad.dataset.closing) return;
        if (pad.owners.size) return reach();
        const bottom = view.scrollY + page.clientHeight;
        if (bottom <= pad.base) {
          pad.remove();
          return;
        }
        pad.dataset.closing = 'true';
        at(bottom);
        const gone = () => {
          if (view.scrollY + page.clientHeight > pad.base + 1) return;
          view.removeEventListener('scroll', gone);
          pad.remove();
        };
        view.addEventListener('scroll', gone);
        return;
      }
      if (pad?.dataset.closing) {
        pad.remove();
        pad = null;
      }
      if (!pad) {
        pad = el(doc, 'div', `${CSS}-room`);
        pad.setAttribute('aria-hidden', 'true');
        pad.setAttribute('data-hc-keep', '');
        pad.base = page.scrollHeight;
        pad.owners = new Set();
        doc.body.append(pad);
      }
      pad.owners.add(box);
      reach();
    }
    function reveal(item, box) {
      const vh = item.ownerDocument.documentElement.clientHeight;
      const g = gapOf(box);
      if (item.getBoundingClientRect().bottom <= vh - box.offsetHeight - g) return;
      const was = item.style.scrollMarginBlockEnd;
      item.style.scrollMarginBlockEnd = `${box.offsetHeight + g}px`;
      item.scrollIntoView({ block: 'end', inline: 'nearest' });
      item.style.scrollMarginBlockEnd = was;
    }
    const registry = new Map();
    const drawn = new WeakMap();
    const modes = new WeakMap();
    const widths = new WeakMap();
    const anchors = new WeakMap();
    const watching = new WeakMap();
    const MEMBERS = ['shape', 'flatten', 'render', 'pressable_by'];
    const wordsOr = (values) =>
      values.length > 1 ? `${values.slice(0, -1).join(', ')} or ${values.at(-1)}` : values[0];
    function flagProblems(def, native) {
      const out = [];
      for (const key of Object.keys(def))
        if (!MEMBERS.includes(key) && !tipOwn(BLOCK_FLAGS, key)) out.push(`"${key}" is not a block flag`);
      for (const [key, rule] of Object.entries(BLOCK_FLAGS)) {
        const v = def[key];
        if (v === undefined) continue;
        if (key === 'slot' && !native) out.push("slot belongs to the engine's own host block");
        else if (rule.values) {
          if (!rule.values.includes(v)) out.push(`${key} ${JSON.stringify(v)} is not ${wordsOr(rule.values)}`);
        } else if (rule.type === 'boolean') {
          if (typeof v !== 'boolean') out.push(`${key} is not true or false`);
        } else if (rule.type === 'list') {
          if (!Array.isArray(v) || !v.every(tipText)) out.push(`${key} is not a list of words`);
        } else if (!tipText(v)) out.push(`${key} is not a word`);
      }
      if (def.pressable === 'by_content' && typeof def.pressable_by !== 'function')
        out.push('pressable "by_content" needs a pressable_by(block) function');
      return out;
    }
    const flagsOf = (def, native) => {
      const fields = Array.isArray(def.needs_pin) ? def.needs_pin.filter(tipText) : [];
      const always = def.needs_pin_block === true || def.pressable === 'always';
      const own = def.pressable === 'by_content' && typeof def.pressable_by === 'function' ? def.pressable_by : null;
      const asks = (b) => tryCall(own, b) === true;
      return {
        region: BLOCK_FLAGS.region.values.includes(def.region) ? def.region : BLOCK_FLAGS.region.default,
        name_field: typeof def.name_field === 'string' && def.name_field !== '' ? def.name_field : null,
        holds: def.holds === true,
        keeps_node: def.keeps_node === true,
        slot: native && def.slot === true,
        needs_pin_block: def.needs_pin_block === true,
        pressable: (b) => always || fields.some((f) => b[f] === true) || (own !== null && asks(b)),
        elements: Array.isArray(def.elements) ? def.elements.filter(tipText) : [],
        width: BLOCK_FLAGS.width.values.includes(def.width) ? def.width : BLOCK_FLAGS.width.default,
      };
    };
    function register(type, def, native = false) {
      const ok = tipText(type) && tipObject(def) && tipObject(def.shape);
      if (!ok || typeof def.flatten !== 'function' || typeof def.render !== 'function') {
        note(`register|${type}`, 'block(type, { shape, flatten, render }): a name, a shape object and two functions.');
        return false;
      }
      if (registry.get(type)?.native) {
        note(`register|${type}`, `block "${type}" is the engine's own and stays as it is.`);
        return false;
      }
      const bad = flagProblems(def, native);
      if (bad.length)
        note(`flags|${type}`, `block("${type}"): ${bad.join('; ')}; what does not fit is read as the flag's default.`);
      registry.set(type, {
        shape: def.shape,
        flatten: def.flatten,
        render: def.render,
        native,
        ...flagsOf(def, native),
      });
      if (!native) for (const h of handles) h.redescribe();
      return true;
    }
    const holds = (b) => registry.get(b.type)?.holds === true;
    const keepsNode = (b) => registry.get(b.type)?.keeps_node === true;
    const isSlot = (b) => registry.get(b.type)?.slot === true;
    const keptKey = (b) => `${b.type}|${slotId(b.id)}`;
    const inHead = (b) => registry.get(b.type)?.region === 'head';
    function block(type, def) {
      if (RESERVED.includes(type)) {
        note(
          `door|${type}`,
          `block("${type}"): the name belongs to an hovercraft block; it is not registered. Choose another.`,
        );
        return false;
      }
      return register(type, def);
    }
    const heading = (ctx, kicker, title, meta) => {
      const wrap = ctx.part('heading', 'div');
      if (kicker) wrap.append(ctx.part('kicker', 'div', kicker));
      if (title) {
        const line = ctx.part('title', 'div', title);
        const icon = ctx.icon('title');
        if (icon) {
          icon.classList.add(`${CSS}-title-icon`);
          line.prepend(icon);
        }
        wrap.append(line);
      }
      if (meta) wrap.append(ctx.part('meta', 'div', meta));
      return wrap;
    };
    const native = (type, flatten, render, pressable_by) =>
      register(type, { ...NATIVE[type], flatten, render, pressable_by }, true);
    const joined = (...list) => list.filter((w) => w !== '').join(' ');
    native(
      'title',
      (b, _r, ctx) => joined(ctx.words(b.kicker), ctx.words(b.text), ctx.words(b.meta)),
      (b, _r, ctx) => ({ node: heading(ctx, ctx.words(b.kicker), ctx.words(b.text), ctx.words(b.meta)) }),
    );
    const sized = (node, size, type) => {
      const words = NATIVE[type].shape.size.values;
      if (words.includes(size)) node.dataset.size = size;
      else if (String(size ?? '').trim() !== '')
        note(
          `size|${size}`,
          `the tooltip text's size "${size}" is not ${words.join(' or ')}; the text keeps its usual size.`,
        );
      return node;
    };
    native(
      'text',
      (b, _r, ctx) => ctx.plain(b.text),
      (b, _r, ctx) => ({ node: sized(ctx.write(ctx.part('text', 'div'), b.text), b.size, 'text') }),
      (b) => LINK.test(String(b.text)),
    );
    const HTML_AS = NATIVE.html.shape.as;
    native(
      'html',
      (b, _r, ctx) => htmlWords(htmlOf(b.html, ctx.words)),
      (b, _r, ctx) => {
        let as = b.as ?? HTML_AS.default;
        if (typeof as !== 'string' || !tipOwn(HTML_AS.tags, as)) {
          const words = HTML_AS.values;
          note(
            `html|as|${as}`,
            `the tooltip html block's as "${as}" is not ${words.slice(0, -1).join(', ')} or ${words.at(-1)}; it draws as ${HTML_AS.default}.`,
          );
          as = HTML_AS.default;
        }
        const node = ctx.part(as, HTML_AS.tags[as]);
        node.classList.add(`${CSS}-html`);
        node.append(ctx.doc.importNode(htmlOf(b.html, ctx.words), true));
        if (as === 'badge' && tipText(b.tone)) node.dataset.tone = b.tone;
        if (as === 'text') sized(node, b.size, 'html');
        if (as !== 'title') return { node };
        const wrap = ctx.part('heading', 'div');
        wrap.append(node);
        return { node: wrap };
      },
      (b) => [...htmlOf(b.html, String).querySelectorAll(PRESSABLE)].some((n) => !n.matches(INERT)),
    );
    native(
      'badge',
      (b, _r, ctx) => ctx.words(b.text),
      (b, _r, ctx) => {
        const badge = ctx.part('badge', 'span', ctx.words(b.text));
        const tone = tipText(b.tone) ? ctx.words(b.tone).trim() : '';
        if (tone !== '' && tone !== DASH) badge.dataset.tone = tone;
        return { node: badge };
      },
    );
    native(
      'fields',
      (b, _r, ctx) =>
        joined(
          ...(Array.isArray(b.fields) ? b.fields : [])
            .filter(tipObject)
            .map((f) => `${ctx.words(f.label)} ${ctx.words(f.value)}`.trim()),
        ),
      (b, _r, ctx) => {
        const dl = el(ctx.doc, 'dl', `${CSS}-fields`);
        for (const f of Array.isArray(b.fields) ? b.fields : []) {
          if (!tipObject(f)) continue;
          const row = el(ctx.doc, 'div');
          row.append(el(ctx.doc, 'dt', '', ctx.words(f.label)), el(ctx.doc, 'dd', '', ctx.words(f.value)));
          dl.append(row);
        }
        return { node: dl };
      },
    );
    native(
      'code',
      (b, record, ctx) => {
        const code = codeOf(record, b);
        if (code === null) return '';
        const lines = code.split(/\r\n|\r|\n/);
        const said = (lines.find((l) => l.trim() !== '') ?? '').trim();
        const first = said.length > 120 ? `${said.slice(0, 120).trimEnd()}…` : said;
        const key = `code_${lines.length === 1 ? 'line' : 'lines'}${first ? '' : '_empty'}`;
        return formatLabel((ctx?.labels ?? DEFAULT_LABELS)[key], { n: lines.length, first });
      },
      (b, record, ctx) => {
        const code = codeOf(record, b);
        if (code === null) return null;
        const { doc, pinned } = ctx;
        const wrap = ctx.part('code', 'div');
        const pre = el(doc, 'pre');
        const inner = el(doc, 'code', '', code);
        if (tipText(b.language)) inner.dataset.language = b.language;
        pre.append(inner);
        wrap.append(pre);
        if (pinned) {
          const cue = () => {
            const room = pre.scrollWidth - pre.clientWidth;
            const rtl = doc.defaultView?.getComputedStyle(pre).direction === 'rtl';
            const left = pre.scrollLeft - (rtl ? -room : 0);
            const right = (rtl ? 0 : room) - pre.scrollLeft;
            wrap.classList.toggle(`${CSS}-code-more-right`, room > 1 && right > 1);
            wrap.classList.toggle(`${CSS}-code-more-left`, room > 1 && left > 1);
          };
          pre.addEventListener('scroll', cue, { passive: true });
          const View = doc.defaultView;
          if (typeof View?.ResizeObserver === 'function') new View.ResizeObserver(cue).observe(pre);
        }
        if (pinned && b.copy === true) {
          const bar = el(doc, 'div', `${CSS}-copybar`);
          const button = el(doc, 'button', `${CSS}-copy`, (ctx.labels ?? DEFAULT_LABELS).copy);
          button.type = 'button';
          const status = el(doc, 'span', `${CSS}-status`);
          status.setAttribute('role', 'status');
          button.addEventListener('click', (e) => ctx.copy(code, status, e.detail === 0 ? 'key' : 'click'));
          bar.append(button, status);
          wrap.append(bar);
        }
        return { node: wrap };
      },
    );

    native(
      'group',
      () => '',
      (b, _r, ctx) => {
        const node = ctx.part('group', 'div');
        const { direction, gap, columns } = NATIVE.group.shape;
        node.dataset.direction = direction.values.includes(b.direction) ? b.direction : direction.default;
        if (gap.values.includes(b.gap)) node.dataset.gap = b.gap;
        if (
          node.dataset.direction === 'row' &&
          Number.isInteger(b.columns) &&
          b.columns >= columns.min &&
          b.columns <= columns.max
        )
          node.dataset.columns = String(b.columns);
        return { node };
      },
    );

    const hosts = new Map();
    const LENGTH = /^(0|([0-9]+(\.[0-9]+)?|\.[0-9]+)(px|rem|em|vh|vw|%))$|^var\(--[A-Za-z0-9_-]+\)$/;
    const lengthOf = (v) => {
      if (typeof v === 'number') return Number.isFinite(v) && v >= 0 ? `${v}px` : null;
      return typeof v === 'string' && LENGTH.test(v) ? v : null;
    };
    function host(slot, handler) {
      const id = slotId(slot);
      const ok = tipObject(handler) && typeof handler.mount === 'function' && typeof handler.destroy === 'function';
      if (!id || !ok) {
        note(
          `host|door|${id}`,
          'host(slot, { mount, destroy, resize?, mode? }): a slot id and a handler with mount and destroy.',
        );
        return false;
      }
      hosts.set(id, handler);
      return true;
    }
    const jsonOf = (v) => {
      try {
        return JSON.parse(JSON.stringify(v));
      } catch {
        return {};
      }
    };
    function hostSlot(node, b) {
      const slot = slotId(b.id);
      node.setAttribute('data-hc-host', slot);
      const room = lengthOf(b.height);
      if (room) node.style.minHeight = room;
      else node.style.removeProperty('min-height');
      if (!room && b.height !== undefined && b.height !== null)
        note(
          `host|height|${slot}`,
          `the host block "${slot}": height must be a length such as 12rem or 240 (pixels); it is left out.`,
        );
      return node;
    }
    native(
      'host',
      () => '',
      (b, _r, ctx) => {
        const slot = slotId(b.id);
        if (!ctx.pinned) {
          note(`host|hint|${slot}`, `the host block "${slot}" is drawn in a pinned tip only; a hint leaves it out.`);
          return null;
        }
        const node = hostSlot(el(ctx.doc, 'div', `${CSS}-host`), b);
        let info = null;
        const mount = (root, { mode }) => {
          const h = hosts.get(slot);
          if (!h) return undefined;
          info = { slot, id: String(ctx.id), kind: ctx.kind, record: jsonOf(ctx.record), mode, pinned: true };
          h.mount(root, info);
          const life = {
            destroy: () => h.destroy(root, info),
            mode: (next) => {
              info.mode = next;
              if (typeof h.mode === 'function') h.mode(root, next);
            },
          };
          if (typeof h.resize === 'function') life.resize = () => h.resize(root, info);
          return life;
        };
        const renew = (record, id, kind, mode, again) => {
          if (again) hostSlot(node, again);
          if (info) Object.assign(info, { record: jsonOf(record), id: String(id), kind, mode });
        };
        return { node, mount, renew };
      },
    );

    const tryCall = (fn, ...args) => {
      try {
        return fn?.(...args);
      } catch (e) {
        note(`life|${e?.message}`, `a tooltip block failed to draw or let go: ${e?.message ?? e}`);
        return undefined;
      }
    };
    const lifeCall = (h, name, ...args) => tryCall((...a) => h.handle?.[name]?.(...a), ...args);
    function endLives(box, info) {
      const ending = drawn.get(box) ?? [];
      drawn.set(box, []);
      box.classList.remove(`${CSS}-wide`);
      if (info.reason !== 'redraw') watching.get(box)?.();
      if (info.reason === 'redraw' || box.classList.contains(`${CSS}-pin`)) giveBack(box);
      for (const h of ending) lifeCall(h, 'destroy', info);
    }
    const widthOf = (box) => box.getBoundingClientRect().width;
    function startLives(box) {
      for (const h of drawn.get(box) ?? []) {
        if (h.mounted) continue;
        h.mounted = true;
        widths.set(box, widthOf(box));
        const handle = tryCall(h.mount, h.node, { box, mode: modes.get(box) ?? 'light' });
        if (tipObject(handle) || typeof handle === 'function') h.handle = handle;
      }
      watchMode(box);
    }
    function watchMode(box) {
      const anchor = anchors.get(box);
      const View = box.ownerDocument.defaultView;
      const was = watching.get(box);
      if (was && was.anchor === anchor) return;
      was?.();
      if (box.classList.contains(`${CSS}-pin`)) return;
      if (!anchor || typeof View?.MutationObserver !== 'function') return;
      let frame = 0;
      let moved = false;
      const seen = new View.MutationObserver((records) => {
        moved ||= records.some((r) => r.attributeName === ANCHOR_ATTR);
        if (frame) return;
        frame = View.requestAnimationFrame(() => {
          frame = 0;
          copyMarks(box, anchors.get(box));
          if (moved) pageOf(box.ownerDocument).hint?.place(false);
          moved = false;
        });
      });
      const watched = [...MARKS, CLASS_ATTR, ANCHOR_ATTR, PRESET_ATTR, SET_ATTR, 'class', 'style'];
      for (let n = anchor; n?.nodeType === 1; n = n.parentElement)
        seen.observe(n, {
          attributes: true,
          attributeFilter: ['data-hc-mode', 'data-bs-theme', ...watched],
        });
      const stop = () => {
        seen.disconnect();
        if (frame) View.cancelAnimationFrame(frame);
        frame = 0;
        watching.set(box, null);
      };
      stop.anchor = anchor;
      watching.set(box, stop);
    }
    const resizing = new WeakSet();
    const forced = new WeakSet();
    function resizeLives(box, force = false) {
      if (!(drawn.get(box) ?? []).some((h) => h.handle)) return;
      if (force) forced.add(box);
      if (resizing.has(box)) return;
      resizing.add(box);
      const run = () => {
        resizing.delete(box);
        const now = widthOf(box);
        if (!forced.delete(box) && now === widths.get(box)) return;
        widths.set(box, now);
        for (const h of drawn.get(box) ?? []) lifeCall(h, 'resize');
      };
      const view = box.ownerDocument.defaultView;
      if (typeof view?.requestAnimationFrame === 'function') view.requestAnimationFrame(run);
      else run();
    }
    function flipLives(box, next) {
      for (const h of drawn.get(box) ?? []) lifeCall(h, 'mode', next);
      resizeLives(box, true);
    }
    const LINK = /\[[^\]]*\]\([^)]+\)/;
    const pressable = (b) => registry.get(b.type)?.pressable(b) === true;
    function withoutHosts(blocks) {
      let kept = blocks.filter((b) => registry.get(b.type)?.needs_pin_block !== true);
      for (let again = true; again; ) {
        const used = new Set(kept.filter(hasParent).map((b) => String(b.parent)));
        const next = kept.filter((b) => !holds(b) || used.has(String(b.id)));
        again = next.length !== kept.length;
        kept = next;
      }
      return kept;
    }
    function moreForm(content, pinned, phone) {
      const m = content.more;
      if (!m) return { hover: false, label: null };
      const hover = m.on === 'hover' && !(phone && m.canPin);
      if (pinned || m.cue !== 'icon' || !m.canPin) return { hover, label: null };
      return { hover, label: !hover ? 'more_pinned' : m.blocks.some(pressable) ? 'more' : null };
    }
    const SVG_NS = 'http://www.w3.org/2000/svg';
    const ICONS = Object.freeze({
      more: '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true" focusable="false"><circle cx="12" cy="12" r="1"/><circle cx="19" cy="12" r="1"/><circle cx="5" cy="12" r="1"/></svg>',
      pin: '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true" focusable="false"><path d="M12 17v5"/><path d="M9 10.76a2 2 0 0 1-1.11 1.79l-1.78.9A2 2 0 0 0 5 15.24V16a1 1 0 0 0 1 1h12a1 1 0 0 0 1-1v-.76a2 2 0 0 0-1.11-1.79l-1.78-.9A2 2 0 0 1 15 10.76V7a1 1 0 0 1 1-1 2 2 0 0 0 0-4H8a2 2 0 0 0 0 4 1 1 0 0 1 1 1z"/></svg>',
      close: '×',
      title: '',
    });
    function iconNode(doc, key, item) {
      if (typeof key !== 'string' || !tipOwn(ICONS, key)) return null;
      const markup = iconsAt(item ?? doc?.documentElement)[key];
      if (!tipText(markup)) return null;
      const frag = doc.importNode(htmlOf(markup, String), true);
      const kids = [...frag.childNodes].filter((c) => c.nodeType !== 3 || c.nodeValue.trim() !== '');
      let out;
      if (kids.length === 1 && kids[0].nodeType === 1) {
        out = kids[0];
      } else {
        out = doc.createElement('span');
        out.append(frag);
      }
      out.setAttribute('aria-hidden', 'true');
      const svgs = out.localName === 'svg' ? [out, ...out.querySelectorAll('svg')] : [...out.querySelectorAll('svg')];
      for (const svg of svgs) svg.setAttribute('focusable', 'false');
      return out;
    }
    function iconInto(node, key, item) {
      const icon = iconNode(node.ownerDocument, key, item);
      if (icon) node.replaceChildren(icon);
      else node.textContent = '';
      return node;
    }
    function cueNode(doc, words, item) {
      const line = el(doc, 'div', `${CSS}-cue`);
      iconInto(line, 'more', item);
      line.append(el(doc, 'span', '', words));
      return line;
    }
    const SWITCH = 3;
    const slotMakers = new Map();
    function slotButtons(name, make) {
      if (typeof name !== 'string' || !name.trim()) {
        note('slot|name', 'slotButtons(name, make): name is a word; nothing registered.');
        return false;
      }
      if (make === null) return slotMakers.delete(name);
      if (typeof make !== 'function') {
        note(`slot-make|${name}`, `slotButtons("${name}", make): make is a function or null; nothing registered.`);
        return false;
      }
      slotMakers.set(name, make);
      return true;
    }
    function markButtons(box, n) {
      const mode = n === 0 ? null : n <= SWITCH ? 'corner' : 'row';
      if (box.dataset.buttons !== (mode ?? undefined)) {
        if (mode) box.dataset.buttons = mode;
        else delete box.dataset.buttons;
      }
      const count = mode ? String(n) : '';
      if (box.style.getPropertyValue(`${PRIV}-buttons-n`) !== count) {
        if (count) box.style.setProperty(`${PRIV}-buttons-n`, count);
        else box.style.removeProperty(`${PRIV}-buttons-n`);
      }
    }
    function slotOf(doc, box, content, { pinned, item, handle, onPin }) {
      const slot = el(doc, 'div', `${CSS}-buttons`);
      const Element = doc.defaultView?.Element;
      const seen = new Set();
      const id = content.rec.id;
      const at = {
        tip: pinned ? 'pin' : 'hint',
        id: id === undefined || id === null || id === '' ? null : String(id),
        kind: content.rec.kind ?? 'row',
        icon: (key) => iconNode(doc, key, item),
      };
      for (const [name, make] of slotMakers) {
        try {
          const made = make(item, at);
          for (const b of Array.isArray(made) ? made : [made]) {
            if (!Element || !(b instanceof Element) || seen.has(b) || b === box || b.contains(box)) continue;
            b.classList.add(`${CSS}-button`);
            slot.append(b);
            seen.add(b);
          }
        } catch (e) {
          note(
            `slot-threw|${name}`,
            `slotButtons("${name}"): its maker threw, so it draws no button: ${e?.message ?? e}`,
          );
        }
      }
      let corner = null;
      if (pinned) {
        corner = iconInto(el(doc, 'button', `${CSS}-button ${CSS}-close`), 'close', item);
        corner.setAttribute('aria-label', content.labels.close);
      } else if (handle) {
        corner = el(doc, 'button', `${CSS}-button ${CSS}-handle`);
        iconInto(corner, 'pin', item);
        corner.setAttribute('aria-label', content.labels.pin);
        corner.tabIndex = -1;
        corner.addEventListener('click', () => onPin?.());
      }
      if (corner) {
        corner.type = 'button';
        slot.append(corner);
      }
      markButtons(box, slot.children.length);
      return slot.children.length ? slot : null;
    }
    function fill(box, content, { pinned, onCopy, item = null, handle = false, onPin = null }) {
      const doc = box.ownerDocument;
      const want = pinned ? keptOf(content).map(keptKey) : [];
      const carried = new Map(
        (drawn.get(box) ?? []).filter((h) => h.mounted && want.includes(h.key)).map((h) => [h.key, h]),
      );
      drawn.set(
        box,
        (drawn.get(box) ?? []).filter((h) => !carried.has(h.key)),
      );
      endLives(box, { reason: 'redraw', by: 'data', via: null });
      const stage = box.cloneNode(false);
      const marks = new Map();
      if (content.label) stage.append(el(doc, 'div', `${CSS}-title`, content.label));
      if (!content.blocks.length && content.reason) {
        stage.append(el(doc, 'div', `${CSS}-line ${CSS}-reason`, reasonWords(content)));
        markButtons(box, 0);
        box.replaceChildren(...stage.childNodes);
        return;
      }
      const ordered = headFirst(content.blocks);
      const kept = [];
      let wide = false;
      const mode = modes.get(box) ?? 'light';
      const ctxFor = (literal) => ({
        ...flatCtx(content, literal),
        doc,
        box,
        pinned,
        mode,
        write: (node, text) => {
          if (!node.parentNode) stage.append(node);
          env.markdown(node, markdownOf(content, text, literal), {
            field: 'tooltip',
            id: content.rec.id,
            notes: false,
          });
          return node;
        },
      });
      const counts = new Map();
      const blockCtx = (ctx, b, nth) => ({
        ...ctx,
        id: content.rec.id,
        kind: content.rec.kind ?? 'row',
        nth,
        item: item?.isConnected ? item : null,
        icon: (key) => iconNode(doc, key, item),
        copy: (text, status, via = 'click') => {
          if (!pinned || !onCopy) {
            note(
              `copy|${b.type}`,
              `the tooltip block "${b.type}": ctx.copy copies in a pinned tip only; check ctx.pinned before it offers Copy.`,
            );
            return;
          }
          onCopy(text, typeof b.field === 'string' ? b.field : undefined, nth, status, via);
        },
        part: (element, tag, text) => el(doc, tag, `${CSS}-${element}`, text),
      });
      const draw = (n, into, ctx) => {
        const b = n.b;
        const nth = counts.get(b.type) ?? 0;
        counts.set(b.type, nth + 1);
        const def = registry.get(b.type);
        if (!def) return;
        let h = null;
        let again = null;
        try {
          if (def.keeps_node) again = carried.get(keptKey(b)) ?? null;
          if (again) {
            const mark = doc.createComment('host slot');
            marks.set(mark, again.node);
            h = { node: mark };
          } else h = def.render(b, content.record, blockCtx(ctx, b, nth));
        } catch (e) {
          note(`render|${b.type}`, `a tooltip ${b.type} block could not be drawn: ${e?.message ?? e}`);
        }
        if (!h) return;
        if (def.keeps_node && !again && h.node && typeof h.mount !== 'function')
          note(
            `keep|${b.type}`,
            `the tooltip block "${b.type}" keeps its node, but render returned no mount; a node with no mount is drawn again at each redraw.`,
          );
        if (h.node && h.node.parentNode !== into) into.append(h.node);
        if (n.kids.length && h.node) {
          const before = kept.length;
          const wasWide = wide;
          for (const k of n.kids) draw(k, h.node, ctx);
          if (!h.node.firstChild) {
            wide = wasWide;
            note(`grp|empty|${b.id}`, `the group "${b.id}" drew no block; it is left out.`);
            h.node.remove();
            kept.length = before;
            return;
          }
        }
        if (again) {
          again.renew?.(content.record, content.rec.id, content.rec.kind ?? 'row', mode, b, blockCtx(ctx, b, nth));
          kept.push(again);
        } else if (typeof h.mount === 'function' && h.node)
          kept.push({
            type: b.type,
            node: h.node,
            mount: h.mount,
            handle: null,
            mounted: false,
            key: def.keeps_node ? keptKey(b) : undefined,
            renew: h.renew,
          });
        const mounts = again !== null || (typeof h.mount === 'function' && h.node);
        if (h.node && (def.width === 'wide' || (def.width !== 'fit' && mounts))) wide = true;
      };
      const shortCtx = ctxFor(content.literal);
      for (const n of treeOf(ordered)) draw(n, stage, shortCtx);
      const phone = (doc.defaultView?.innerWidth ?? Number.POSITIVE_INFINITY) < PHONE;
      const form = moreForm(content, pinned, phone);
      if (content.more && (pinned || form.hover)) {
        const blocks = pinned ? content.more.blocks : withoutHosts(content.more.blocks);
        const wrap = pinned ? stage : el(doc, 'div', `${CSS}-more`);
        const longCtx = ctxFor(content.more.literal);
        for (const n of treeOf(blocks)) draw(n, wrap, longCtx);
        if (!pinned && wrap.firstChild) {
          wrap.setAttribute('tabindex', '-1');
          if (content.more.height) wrap.style.setProperty('--hc-tip-more-max-height', content.more.height);
          stage.append(wrap);
        }
      }
      drawn.set(box, kept);
      if (!pinned && form.label) stage.append(cueNode(doc, content.labels[form.label], item));
      if (content.reason) stage.append(el(doc, 'div', `${CSS}-line ${CSS}-reason`, reasonWords(content)));
      const framed = pinned || overEdge(box);
      box.toggleAttribute('data-frame', framed);
      if (framed) {
        const frame = el(doc, 'div', `${CSS}-scroll`);
        frame.tabIndex = -1;
        frame.append(...stage.childNodes);
        stage.append(frame);
      }
      const slot = slotOf(doc, box, content, { pinned, item, handle, onPin });
      if (slot) stage.prepend(slot);
      const frameOf = () => box.querySelector(`:scope > .${CSS}-scroll`);
      const old = frameOf();
      const scrolled = old?.scrollTop ?? 0;
      const capped = old && box.dataset.cap ? [old.style.maxHeight, old.style.overflowY] : null;
      const active = doc.activeElement;
      const oldSlot = box.querySelector(`:scope > .${CSS}-buttons`);
      const focused = oldSlot?.contains(active) ? [...oldSlot.children].indexOf(active) : -1;
      refill(box, stage, marks);
      const frame = frameOf();
      if (frame && capped) [frame.style.maxHeight, frame.style.overflowY] = capped;
      if (scrolled && frame && frame.scrollTop !== scrolled) frame.scrollTop = scrolled;
      if (focused >= 0 && !box.contains(doc.activeElement))
        slot?.children[Math.min(focused, slot.children.length - 1)]?.focus({ preventScroll: true });
      if (!pinned) stopsOff(box);
      if (wide || box.querySelector(`.${CSS}-group[data-direction="row"]`)) box.classList.add(`${CSS}-wide`);
    }
    function refill(box, stage, marks) {
      if (!marks.size) {
        box.replaceChildren(...stage.childNodes);
        return;
      }
      const markIn = (n) => [...marks.keys()].find((m) => n.contains(m));
      const sync = (to, from) => {
        for (const a of [...to.attributes]) if (!from.hasAttribute(a.name)) to.removeAttribute(a.name);
        for (const a of from.attributes) if (to.getAttribute(a.name) !== a.value) to.setAttribute(a.name, a.value);
      };
      const shift = (into, t, at) => {
        let moved = false;
        if (typeof into.moveBefore === 'function' && t.isConnected && into.isConnected) {
          try {
            into.moveBefore(t, at);
            moved = true;
          } catch {
            moved = false;
          }
        }
        if (!moved) into.insertBefore(t, at);
      };
      const merge = (into, from) => {
        const stays = new Set();
        const targets = [];
        for (const c of [...from.childNodes]) {
          if (marks.has(c)) {
            targets.push(marks.get(c));
            stays.add(marks.get(c));
            continue;
          }
          const m = c.nodeType === 1 ? markIn(c) : null;
          const old = m ? [...into.children].find((o) => o.contains(marks.get(m)) && o.tagName === c.tagName) : null;
          if (old) {
            sync(old, c);
            merge(old, c);
            targets.push(old);
            stays.add(old);
          } else targets.push(c);
        }
        let at = into.firstChild;
        for (const t of targets) {
          if (t === at) {
            at = at.nextSibling;
            continue;
          }
          if (stays.has(t)) {
            while (at && at !== t && !stays.has(at)) {
              const next = at.nextSibling;
              at.remove();
              at = next;
            }
            if (at === t) {
              at = at.nextSibling;
              continue;
            }
          }
          shift(into, t, at);
        }
        while (at) {
          const next = at.nextSibling;
          if (!targets.includes(at)) at.remove();
          at = next;
        }
      };
      merge(box, stage);
      for (const [m, slot] of marks) {
        if (!m.isConnected) continue;
        const parent = m.parentNode;
        if (typeof parent.moveBefore === 'function' && slot.isConnected) {
          try {
            parent.moveBefore(slot, m);
          } catch {
            parent.insertBefore(slot, m);
          }
        } else parent.insertBefore(slot, m);
        m.remove();
      }
    }

    function copyText(doc, text, near, done) {
      const nav = doc.defaultView?.navigator;
      if (nav?.clipboard?.writeText && doc.defaultView.isSecureContext) {
        nav.clipboard.writeText(text).then(
          () => done(true),
          () => done(copyOld(doc, text, near)),
        );
      } else done(copyOld(doc, text, near));
    }
    function copyOld(doc, text, near) {
      const had = doc.activeElement;
      const area = el(doc, 'textarea', `${CSS}-copying`);
      area.value = text;
      area.setAttribute('readonly', '');
      (near ?? doc.body).append(area);
      area.select();
      let ok = false;
      try {
        ok = doc.execCommand('copy');
      } catch {
        ok = false;
      }
      area.remove();
      if (had?.isConnected) had.focus({ preventScroll: true });
      return ok;
    }

    const pages = new WeakMap();
    function pageOf(doc) {
      if (!pages.has(doc))
        pages.set(doc, {
          hint: null,
          pins: [],
          get pin() {
            return this.pins.at(-1) ?? null;
          },
          keys: false,
          skip: false,
          skipTimer: 0,
          glide: null,
          glideTimer: 0,
        });
      return pages.get(doc);
    }
    const PRESS = 'button, a[href], summary, [role="button"]';
    const TABBABLE = 'a[href], button, input, select, textarea, summary, [tabindex]';
    const FOCUSABLE =
      'a[href], button, input, select, textarea, summary, [tabindex], [contenteditable]:not([contenteditable="false"]), iframe, embed, object, area[href], audio[controls], video[controls]';
    const deepAll = (root, selector, into = []) => {
      for (const n of root.querySelectorAll('*')) {
        if (n.matches(selector)) into.push(n);
        if (n.shadowRoot) deepAll(n.shadowRoot, selector, into);
      }
      return into;
    };
    const shadowRoots = (root, into = []) => {
      for (const n of root.querySelectorAll('*')) {
        if (n.shadowRoot) {
          into.push(n.shadowRoot);
          shadowRoots(n.shadowRoot, into);
        }
      }
      return into;
    };
    const activeNow = (doc) => {
      let a = doc.activeElement;
      while (a?.shadowRoot?.activeElement) a = a.shadowRoot.activeElement;
      return a;
    };
    const PRESSABLE = `${FOCUSABLE}, [role="button"]`;
    const INERT = [
      ':disabled',
      'input[type="hidden"]',
      '[aria-disabled="true"]',
      `[tabindex^="-"]:not(${PRESS}, input, select, textarea)`,
    ].join(', ');
    const tookOff = new WeakMap();
    const tabbable = (n) => n.tabIndex >= 0 || (n.isContentEditable && !n.hasAttribute('tabindex'));
    const inOrder = (n) => tabbable(n) || tookOff.has(n);
    const oneGroup = (a, b) =>
      a.type === 'radio' && b.type === 'radio' && !!a.name && a.name === b.name && a.form === b.form;
    const hiddenUp = (n) => {
      for (let e = n; e; e = e.parentElement ?? e.getRootNode().host) if (e.matches?.('[hidden], [inert]')) return true;
      return false;
    };
    const reachable = (n) =>
      !hiddenUp(n) &&
      (typeof n.checkVisibility === 'function'
        ? n.checkVisibility({ visibilityProperty: true })
        : n.getClientRects().length > 0 && n.ownerDocument.defaultView?.getComputedStyle(n).visibility !== 'hidden');
    const focusables = (box) => {
      const stops = [];
      for (const n of deepAll(box, FOCUSABLE)) {
        if (!inOrder(n) || n.matches(':disabled') || !reachable(n)) continue;
        const k = stops.findIndex((m) => oneGroup(m, n));
        if (k < 0) stops.push(n);
        else if (n.checked && !stops[k].checked) stops[k] = n;
      }
      return stops;
    };
    const stepFrom = (stops, at, back) => {
      const i = at.type === 'radio' ? stops.findIndex((n) => n === at || oneGroup(n, at)) : stops.indexOf(at);
      if (i >= 0) return i + (back ? -1 : 1);
      if (back) {
        let before = -1;
        stops.forEach((n, k) => {
          if (n.compareDocumentPosition(at) & Node.DOCUMENT_POSITION_FOLLOWING) before = k;
        });
        return before;
      }
      const next = stops.findIndex((n) => at.compareDocumentPosition(n) & Node.DOCUMENT_POSITION_FOLLOWING);
      return next < 0 ? stops.length : next;
    };
    const stopsOff = (box) => {
      for (const n of deepAll(box, FOCUSABLE))
        if (tabbable(n)) {
          tookOff.set(n, n.getAttribute('tabindex'));
          n.tabIndex = -1;
        }
    };
    const takeOver = (added, dropped) => {
      for (const [old, was] of dropped) {
        if (old.matches(':disabled') || (reachable(old) && !old.closest('[aria-hidden="true"]'))) continue;
        const next = old.nextElementSibling;
        if (!next || !added.some((a) => a === next || a.contains(next))) continue;
        const n = [next, ...next.querySelectorAll(FOCUSABLE)].find(
          (m) => m.matches(FOCUSABLE) && m.getAttribute('tabindex') === '-1' && !tookOff.has(m),
        );
        if (n) tookOff.set(n, was);
      }
    };
    const giveBack = (root) => {
      for (const n of deepAll(root, FOCUSABLE)) {
        if (!tookOff.has(n)) continue;
        const was = tookOff.get(n);
        tookOff.delete(n);
        if (was === null) n.removeAttribute('tabindex');
        else n.setAttribute('tabindex', was);
      }
    };
    const STOP =
      'a[href], button:not([disabled]), [role="tab"], [role="button"], [role="link"], [role="menuitem"], [role="option"], [tabindex]:not([tabindex^="-"])';
    const NOT_STOP =
      'dialog, main, nav, aside, section, form, [role="dialog"], [role="alertdialog"], [role="main"], [role="navigation"], [role="region"], [role="tabpanel"], [role="complementary"], [role="form"], [role="search"]';
    const labelOf = (n) => {
      const copy = n.cloneNode(true);
      for (const d of copy.querySelectorAll(`.${CSS}-desc`)) d.remove();
      return copy.textContent.trim();
    };
    const focusRoot = (target) => {
      if (target === target.ownerDocument.body) {
        target.ownerDocument.activeElement?.blur?.();
        return;
      }
      const added = !target.hasAttribute('tabindex');
      if (added) target.setAttribute('tabindex', '-1');
      target.focus({ preventScroll: true });
      if (added) target.addEventListener('blur', () => target.removeAttribute('tabindex'), { once: true });
    };
    function nextAfter(doc, part) {
      const scope = part.closest(MODAL) ?? doc;
      const all = [...scope.querySelectorAll(TABBABLE)].filter(
        (n) =>
          !part.contains(n) &&
          !n.closest(`.${CSS}`) &&
          n.tabIndex >= 0 &&
          !n.disabled &&
          n.getClientRects().length &&
          !n.closest('[inert], [hidden]'),
      );
      const after = all.find((n) => part.compareDocumentPosition(n) & Node.DOCUMENT_POSITION_FOLLOWING);
      return after ?? (scope === doc ? null : (all[0] ?? null));
    }

    function listenPage(doc) {
      const page = pageOf(doc);
      if (page.keys) return;
      page.keys = true;
      const view = doc.defaultView;
      const onKey = (e) => {
        if (e.isComposing || e.keyCode === 229) return;
        if (e.key === 'Escape' && page.hint) {
          page.hint.handle.hideHint(false, { reason: 'escape', by: 'reader', via: 'key' });
          e.preventDefault();
          e.stopPropagation();
        } else if (e.key === 'Tab' && e.shiftKey && page.pins.some((q) => doc.activeElement === q.after())) {
          const stops = focusables(page.pins.find((q) => doc.activeElement === q.after()).box);
          if (!stops.length) return;
          e.preventDefault();
          e.stopPropagation();
          stops.at(-1).focus();
        }
      };
      const onMove = (e) => {
        if (e?.target?.closest?.(`[${ATTR_PREFIX}-box]`)) return;
        if (page.hint) page.hint.place(false, page.hint.kept === true);
        for (const q of [...page.pins]) q.place(false);
      };
      let size = `${view.innerWidth}x${view.innerHeight}`;
      const onSize = () => {
        if (doc.documentElement.clientWidth < PHONE) {
          const floating = page.pins.filter((q) => q.floats());
          for (const old of floating.slice(0, -1)) {
            old.handle.closePin({ reason: 'replaced', by: 'reader', via: null }, false, old);
          }
        }
        const now = `${view.innerWidth}x${view.innerHeight}`;
        const fresh = now !== size;
        size = now;
        if (page.hint) page.hint.place(true, !fresh && page.hint.kept === true);
        for (const q of [...page.pins]) {
          q.place(true, fresh);
          if (page.pins.includes(q)) resizeLives(q.box);
        }
        if (page.hint) resizeLives(boxesOf(doc).hint);
      };
      const onEscape = (e) => {
        if (e.key !== 'Escape' || e.defaultPrevented || e.isComposing || !page.pin) return;
        const q = page.pins.find((x) => x.box.contains(doc.activeElement)) ?? page.pin;
        const modal = doc.activeElement?.closest?.(MODAL);
        if (modal && !modal.contains(q.box)) return;
        q.handle.closePin({ reason: 'escape', by: 'reader', via: 'key' }, true, q);
        e.preventDefault();
      };
      view.addEventListener('keydown', onKey, true);
      view.addEventListener('keydown', onEscape);
      const onPress = (e) => {
        page.pressIn = !!e.target?.closest?.(`.${CSS}-pin`);
      };
      doc.addEventListener('pointerdown', onPress, true);
      doc.addEventListener('scroll', onMove, true);
      view.addEventListener('resize', onSize);
      env.revealed?.(doc, () => [...page.pins].map((q) => q.check('reader')));
    }

    const reasonOf = (n) =>
      n.getAttribute('aria-disabled') === 'true' && tipText(n.dataset.reason)
        ? {
            id: n.dataset.id ?? '',
            kind: 'row',
            label: labelOf(n),
            row: null,
            index: 0,
            reason: n.dataset.reason,
          }
        : null;
    function tips(
      host,
      {
        box,
        selector,
        record = reasonOf,
        content = null,
        pin = false,
        when = () => true,
        side = 'below',
        placement = 'auto',
        anchor = null,
        focusAt = null,
        align = 'item',
        label = false,
        look = null,
        roles = [],
        beside = false,
        root = null,
      } = {},
    ) {
      const doc = box.ownerDocument;
      const page = pageOf(doc);
      const owner = root ?? host?.root ?? box;
      const kit = boxesOf(doc);
      const pinHow = (n) => (typeof pin === 'function' ? pin(n) : pin);
      const pinsAt = (n) => pinHow(n) === true || pinHow(n) === 'manual';
      const canPin = (n) => !X.disabledAt(n) && pinsAt(n);
      const partOf = (t) => t?.closest?.(PART) ?? null;
      const sideOf = () => (typeof side === 'function' ? side() : side);
      const S = {
        timer: 0,
        leave: 0,
        awayOff: null,
        seenHint: null,
        stopHintWatch: null,
        inHint: false,
        hintAt: null,
        shrunkAt: null,
        shrunk: null,
        lastPointer: 'mouse',
        hovered: false,
        gone: false,
        pointerX: null,
        made: 0,
        itemWatchers: new Set(),
        drags: new Set(),
        swallows: new Set(),
      };
      const uidBase = `${CSS}-${numberOf(owner)}`;
      const P = { host, box, selector, when, focusAt, align, doc, page, owner, uidBase };
      const X = {};

      const items = () => [...box.querySelectorAll(selector)].filter((n) => box.contains(n));
      const itemOf = (target) => {
        const n = target?.closest?.(selector);
        if (n?.contains(target.closest(`[${ATTR_PREFIX}-box]`))) return null;
        return n && box.contains(n) ? n : null;
      };
      const recOf = (n) => {
        try {
          return record(n);
        } catch (e) {
          note(`record|${selector}`, `a part's tip record threw; that item has no tip. ${e?.message ?? ''}`);
          return null;
        }
      };
      const byId = (id) => items().find((n) => String(recOf(n)?.id) === String(id)) ?? null;
      const overOf = (n) => {
        if (typeof content !== 'function') return null;
        try {
          return content(n);
        } catch {
          return null;
        }
      };
      const settingsFor = (n) => {
        const at = settingsAt(n);
        at.own_template = at.named_at !== null && (at.named_at === owner || owner.contains(at.named_at));
        at.own_more_template =
          at.more_named_at !== null && (at.more_named_at === owner || owner.contains(at.more_named_at));
        return at;
      };
      const contentFor = (n) => {
        if (!when(n)) return null;
        const c = contentOf(recOf(n), settingsFor(n), {
          over: overOf(n),
          label: typeof label === 'function' ? label(n) : label,
        });
        if (c?.more) {
          if (c.more.on === 'pin' && !pinsAt(n)) {
            note(
              `more-pin|${selector}`,
              'a long form that shows when pinned needs an item that can pin; left out (pin it, or set tooltip_more_on to hover).',
            );
            c.more = null;
          } else c.more.canPin = canPin(n) && !focusOf(n)?.matches(':disabled');
        }
        return c;
      };
      const PLACE_ATTR = `${ATTR_PREFIX}-placement`;
      const placementOf = (n) => {
        const set = first(n, ({ mine, attr }) => {
          const text = attr(PLACE_ATTR);
          if (text !== null) return placementWord(text, PLACE_ATTR);
          if (mine && tipOwn(mine, 'placement')) return mine.placement;
          return undefined;
        });
        if (set !== undefined) return set;
        const given = typeof placement === 'function' ? placement(n) : placement;
        return given === 'auto' || given === undefined || given === null ? 'auto' : placementWord(given, 'ui.tips');
      };
      const joinOf = (n) => joinAt(n);
      const HANDLE_ATTR = `${ATTR_PREFIX}-pin-handle`;
      const handleOf = (n) => {
        const on = first(n, ({ mine, attr }) => {
          const text = attr(HANDLE_ATTR);
          if (text !== null) return text.trim().toLowerCase() !== 'false';
          if (mine && tipOwn(mine, 'pin_handle')) return mine.pin_handle;
          return undefined;
        });
        return on === true && canPin(n);
      };
      const hintSig = (n, c) => `${keyOf(c)}|${handleOf(n) ? 1 : 0}`;
      const hintSlot = (n) => ({
        item: n,
        handle: handleOf(n),
        onPin: () => X.pinTo(recOf(n)?.id ?? '', { by: 'reader', via: 'click' }, n),
      });
      const rootEl = () => (owner === doc.documentElement ? doc.body : owner);
      const anchorOf = (n) => (typeof anchor === 'function' ? anchor(n) : null) ?? focusOf(n);
      const focusOf = (n) => {
        const given = typeof focusAt === 'function' ? focusAt(n) : null;
        if (given) return given;
        if (n.matches(FOCUSABLE)) return n;
        const up = stopAround(n);
        return up && !several(up) ? up : n;
      };
      const stopAround = (n) => {
        const up = n.parentElement?.closest(`${STOP}, a`);
        return !up || up === box || up === owner || !box.contains(up) || up.matches(NOT_STOP) ? null : up;
      };
      const several = (up) => {
        let held = 0;
        for (const i of up.querySelectorAll(selector)) if (box.contains(i) && ++held > 1) return true;
        return false;
      };
      const sharedStop = (n) => {
        if ((typeof focusAt === 'function' && focusAt(n)) || n.matches(FOCUSABLE)) return null;
        const up = stopAround(n);
        return up && several(up) ? up : null;
      };
      const itemAt = (target) => {
        const n = itemOf(target);
        if (n || !target?.querySelectorAll) return n;
        return [...target.querySelectorAll(selector)].find((i) => box.contains(i) && focusOf(i) === target) ?? null;
      };
      const besideOf = (n) => (typeof beside === 'function' ? beside(n) : beside ? box : null);
      const pinBeside = (n) => (typeof beside === 'function' ? beside(n) : box);
      const atPointer = (n) => (typeof align === 'function' ? align(n) : align) === 'pointer';
      const xOf = (n) => (atPointer(n) ? S.pointerX : null);
      const looks = (b, from = null) => {
        if (look && b.dataset.look !== look) b.dataset.look = look;
        else if (!look && b.dataset.look) delete b.dataset.look;
        for (const role of roles) {
          const own = from ? (doc.defaultView?.getComputedStyle(from).getPropertyValue(role).trim() ?? '') : '';
          if (own) b.style.setProperty(role, own);
          else b.style.removeProperty(role);
        }
      };
      Object.assign(X, {
        pinHow,
        canPin,
        partOf,
        sideOf,
        items,
        byId,
        contentFor,
        PLACE_ATTR,
        placementOf,
        joinOf,
        HANDLE_ATTR,
        hintSig,
        hintSlot,
        rootEl,
        anchorOf,
        focusOf,
        sharedStop,
        itemAt,
        besideOf,
        pinBeside,
        atPointer,
        xOf,
        looks,
      });
      Object.assign(X, describer(P, S, X));
      Object.assign(X, hinter(P, S, X));
      Object.assign(X, input(P, S, X));
      Object.assign(X, pinner(P, S, X));

      Object.assign(X, { hitOwns });
      X.watch.observe(box, { childList: true, subtree: true });
      X.describe();

      box.addEventListener('pointerover', X.over);
      box.addEventListener('pointerout', X.out);
      box.addEventListener('pointerdown', X.down);
      box.addEventListener('pointermove', X.moved);
      box.addEventListener('keydown', X.keys, true);
      box.addEventListener('keydown', X.escapeInPart);
      box.addEventListener('focusin', X.focus);
      box.addEventListener('focusout', X.blur);
      box.addEventListener('click', X.tap);
      kit.hint.addEventListener('pointerover', X.hintOver);
      kit.hint.addEventListener('pointermove', X.hintMove);
      kit.hint.addEventListener('pointerout', X.hintOut);
      kit.hint.addEventListener('mousedown', X.hintDown);
      const partOver = (e) => {
        if (partOf(e.target)) X.hintOver(e);
      };
      const partOut = (e) => {
        if (partOf(e.target)) X.hintOut(e);
      };
      doc.addEventListener('pointerover', partOver);
      doc.addEventListener('pointerout', partOut);

      function hideByHost() {
        return X.hideHint(false, hostInfo());
      }
      function showByHost(el) {
        if (el?.nodeType !== 1) {
          note('show|element', 'show(el): el must be an element.');
          return false;
        }
        if (!el.isConnected) {
          note('show|connected', 'show(el): el is not in the page.');
          return false;
        }
        const n = itemAt(el);
        if (!n) {
          note('show|item', 'show(el): el is not an item of this part.');
          return false;
        }
        if (X.pinsHere().some((q) => q.anchor() === n)) return true;
        if (page.hint?.handle === handle && page.hint.anchor === n) {
          page.hint.held = true;
          return true;
        }
        if (!contentFor(n)) {
          note('show|tip', 'show(el): el has no tip to show.');
          return false;
        }
        if (!n.getClientRects().length) {
          note('show|drawn', 'show(el): el is not drawn (hidden), so it has no place for a tip.');
          return false;
        }
        clearTimeout(S.timer);
        clearTimeout(S.leave);
        X.showHint(n, 'command', 'host');
        return page.hint?.handle === handle && page.hint.anchor === n;
      }
      function hitOwns(n) {
        return NAMES.standalone && n.matches(':disabled') && !!recOf(n)?.reason;
      }
      function hitOn(n) {
        S.hovered = true;
        S.lastPointer = 'mouse';
        entries.delete(n);
        clearTimeout(S.leave);
        if (page.hint?.handle === handle && page.hint.anchor !== n)
          X.hideHint(true, X.closeWhy('leave'), X.canOpenNow(n));
        X.soon(n, 'pointer');
      }
      function hitOff(n) {
        S.hovered = false;
        clearTimeout(S.timer);
        clearTimeout(S.leave);
        const open = page.hint;
        if (open?.handle !== handle || open.anchor !== n || open.how === 'tap') return;
        S.leave = setTimeout(() => X.hideHint(true, X.closeWhy('leave')), LEAVE_MS);
      }
      function hitTap(n, type) {
        S.lastPointer = type;
        if (contentFor(n)) X.tapOn(n, type !== 'mouse');
      }

      const handle = {
        hideHint: X.hideHint,
        closePin: X.closePin,
        pin: (id, info) => X.pinTo(id, info),
        close: (info = {}) => X.shutAll(info),
        get pinned() {
          return X.pinned();
        },
        has: (id) => X.pinsHere().some((q) => q.id === String(id)),
        unpin: (id, info) => X.shutAll(info, (q) => q.id === String(id)),
        away: (info) => X.shutAll(info, (q) => q.floats()),
        element: (id) => byId(id),
        box,
        pinElement: (n, info) => X.pinTo(recOf(n)?.id ?? '', info, n),
        itemAt,
        focusOf,
        showTap: (n, real = true) => {
          const c = contentFor(n);
          if (c) X.tapOn(n, real && S.lastPointer !== 'mouse');
        },
        under: (at) => at === doc.documentElement || at.contains(box) || box.contains(at),
        redescribe() {
          X.undescribe();
          X.describe();
          X.checkOpen('data');
        },
        refresh(info = {}) {
          X.describe();
          X.checkOpen(info.by ?? 'data');
        },
        hide: hideByHost,
        show: showByHost,
        hitOn,
        hitOff,
        hitTap,
        hitOwns,
        destroy() {
          if (S.gone) return;
          S.gone = true;
          handles.delete(handle);
          if (page.glide?.handle === handle) X.clearGlide();
          X.hideHint(false, goneInfo());
          for (const q of X.pinsHere()) X.closePin({ reason: 'gone', by: 'data', via: null }, false, q);
          for (const stop of [...S.drags, ...S.swallows]) stop();
          X.watch.disconnect();
          X.undescribe();
          box.removeEventListener('pointerover', X.over);
          box.removeEventListener('pointerout', X.out);
          box.removeEventListener('pointerdown', X.down);
          box.removeEventListener('pointermove', X.moved);
          box.removeEventListener('keydown', X.keys, true);
          box.removeEventListener('keydown', X.escapeInPart);
          box.removeEventListener('focusin', X.focus);
          box.removeEventListener('focusout', X.blur);
          box.removeEventListener('click', X.tap);
          kit.hint.removeEventListener('pointerover', X.hintOver);
          kit.hint.removeEventListener('pointermove', X.hintMove);
          kit.hint.removeEventListener('pointerout', X.hintOut);
          kit.hint.removeEventListener('mousedown', X.hintDown);
          doc.removeEventListener('pointerover', partOver);
          doc.removeEventListener('pointerout', partOut);
        },
      };
      Object.assign(X, { handle });
      handles.add(handle);
      const outward = Object.freeze({
        pin: handle.pin,
        close: handle.close,
        get pinned() {
          return X.pinned();
        },
        element: handle.element,
        refresh: handle.refresh,
        hide: hideByHost,
        show: showByHost,
        destroy: handle.destroy,
      });
      inner.set(outward, handle);
      return outward;
    }

    function describer(P, S, X) {
      const { box, doc, page, uidBase, when } = P;
      const DESC = `${CSS}-desc`;
      const describedAs = (n) =>
        (n.getAttribute('aria-describedby') ?? '')
          .split(/\s+/)
          .filter(Boolean)
          .map((id) => doc.getElementById(id)?.textContent ?? '');
      const VOID =
        'input, select, textarea, img, iframe, video, audio, canvas, svg, area, br, hr, embed, object, meter, progress';
      const mine = (n) =>
        (n.getAttribute('aria-describedby') ?? '').split(/\s+/).some((id) => id.startsWith(`${uidBase}-`));
      const addDesc = (n, words, first = false) => {
        const d = el(doc, 'span', DESC, words);
        d.hidden = true;
        S.made += 1;
        d.id = `${uidBase}-${S.made}`;
        if (n.matches(VOID)) n.after(d);
        else if (n.tagName === 'TR') (n.firstElementChild ?? n).append(d);
        else n.append(d);
        const was = n.getAttribute('aria-describedby');
        const now = was ? (first ? `${d.id} ${was}` : `${was} ${d.id}`) : d.id;
        if (now !== was) n.setAttribute('aria-describedby', now);
        return d.id;
      };
      const madeFor = new WeakMap();
      const squash = (text) =>
        String(text ?? '')
          .replace(/\s+/g, ' ')
          .trim()
          .toLowerCase();
      const NAMED_BY_WORDS =
        'button, a[href], summary, h1, h2, h3, h4, h5, h6, [role="button"], [role="link"], [role="tab"], [role="menuitem"], [role="option"], [role="checkbox"], [role="radio"], [role="switch"], [role="treeitem"], [role="heading"]';
      const wordsIn = (n) => {
        const copy = n.cloneNode(true);
        for (const d of copy.querySelectorAll(`.${DESC}, [hidden], [aria-hidden="true"]`)) d.remove();
        return copy.textContent;
      };
      function nameOf(at) {
        const ids = (at.getAttribute('aria-labelledby') ?? '').split(/\s+/).filter(Boolean);
        const targets = ids.map((id) => doc.getElementById(id)).filter(Boolean);
        const named = squash(targets.map(wordsIn).join(' '));
        if (named) return named;
        const labelled = squash(at.getAttribute('aria-label'));
        return labelled || (at.matches(NAMED_BY_WORDS) ? squash(wordsIn(at)) : '');
      }
      function describeItem(item) {
        const n = X.focusOf(item);
        if (!when(item)) return;
        const c = X.contentFor(item);
        if (!c) return;
        const name = String(c.rec.label ?? '');
        const blocks = c.blocks.map((b) => (inHead(b) && name && headName(c, b) === name ? quiet(b) : b));
        const form = moreForm(c, false, false);
        const cue = form.label ? c.labels[form.label] : '';
        const plain = c.blocks.length ? plainOf({ ...c, label: '', blocks }, false, form.hover ? 'pin' : 'short') : '';
        const words = joined(plain, cue);
        const why = c.prefix ? reasonWords(c) : c.reason;
        const shared = X.sharedStop(item);
        const own = [];
        for (const at of shared ? [n, shared] : [n]) {
          const said = describedAs(at);
          if (words && !said.includes(words) && squash(words) !== nameOf(at))
            own.push({ at, id: addDesc(at, words, !!why && said.includes(why)) });
          if (why && !said.includes(why)) own.push({ at, id: addDesc(at, why) });
        }
        madeFor.set(item, own);
      }
      function describe() {
        for (const item of X.items()) {
          if (mine(X.focusOf(item))) continue;
          describeItem(item);
        }
        settle();
      }
      function redescribeItem(item) {
        for (const { at, id } of madeFor.get(item) ?? []) {
          doc.getElementById(id)?.remove();
          const keep = (at.getAttribute('aria-describedby') ?? '').split(/\s+/).filter((d) => d && d !== id);
          if (keep.length) at.setAttribute('aria-describedby', keep.join(' '));
          else at.removeAttribute('aria-describedby');
        }
        madeFor.delete(item);
        describeItem(item);
        settle();
      }
      function undescribe() {
        for (const d of box.querySelectorAll(`.${DESC}`)) {
          if (!d.id.startsWith(`${uidBase}-`)) continue;
          const n = box.querySelector(`[aria-describedby~="${d.id}"]`);
          const was = n?.getAttribute('aria-describedby') ?? '';
          const now = was
            .split(/\s+/)
            .filter((id) => id && id !== d.id)
            .join(' ');
          if (n && now !== was) now ? n.setAttribute('aria-describedby', now) : n.removeAttribute('aria-describedby');
          d.remove();
        }
      }
      function settle() {
        watch.takeRecords();
        for (const w of S.itemWatchers) w.takeRecords();
      }
      const ROOM = `${CSS}-room`;
      const OWN = [ROOM, JOIN_CLS, `${JOIN_CLS}-layer`];
      const isRoom = (x) => OWN.some((c) => x.classList?.contains(c));
      const watch = new MutationObserver((records) => {
        const ours = records.every(
          (r) =>
            [...r.addedNodes].every((x) => x.classList?.contains(DESC) || isRoom(x)) &&
            [...r.removedNodes].every(isRoom),
        );
        if (ours) return;
        describe();
        if (page.hint?.handle === X.handle && !page.hint.anchor.isConnected) X.hideHint(false, goneInfo());
        X.checkOpen('data');
      });
      return { DESC, describe, redescribeItem, undescribe, isRoom, watch };
    }
    function hinter(P, S, X) {
      const { doc, host, page } = P;
      const kit = boxesOf(doc);
      const closeWhy = (reason, via = 'pointer') => ({ reason, by: 'reader', via });
      function clearGlide() {
        clearTimeout(page.glideTimer);
        page.glideTimer = 0;
        page.glide = null;
      }
      const canOpenNow = (n) => {
        if (X.pinsHere().some((q) => q.anchor() === n)) return false;
        const c = X.contentFor(n);
        return !!c && (!c.blocks.length || page.hint?.delayed === true || page.skip);
      };
      function hideHint(moved = false, why = { reason: 'leave', by: 'reader', via: 'pointer' }, keepBox = false) {
        if (page.hint?.handle === X.handle && page.hint.held && HINT_HOLDS.includes(why.reason)) return false;
        clearTimeout(S.timer);
        clearTimeout(S.leave);
        S.timer = 0;
        S.awayOff?.();
        S.awayOff = null;
        S.seenHint?.disconnect();
        S.seenHint = null;
        S.stopHintWatch?.();
        S.stopHintWatch = null;
        S.inHint = false;
        S.hintAt = null;
        X.endShrunk();
        if (page.hint?.handle !== X.handle) return false;
        const closing = page.hint;
        const delayed = closing.delayed;
        const info = hintWhy(why, S.lastPointer);
        const keep = keepBox || why.reason === 'replaced';
        const recordGlide =
          !S.gone && (moved === true || why.reason === 'replaced') && why.reason !== 'pinned' && why.reason !== 'gone';
        const rect =
          recordGlide && !kit.hint.hidden && kit.hint.style.visibility !== 'hidden'
            ? kit.hint.getBoundingClientRect()
            : null;
        if (rect && rect.width > 0) {
          clearGlide();
          page.glide = { rect, anchor: closing.anchor, handle: X.handle };
          page.glideTimer = setTimeout(clearGlide, GLIDE_GRACE);
        } else if (!recordGlide) clearGlide();
        page.hint = null;
        if (why.keep !== closing.anchor) unmarkOpen(closing.anchor, 'hint');
        if (moved !== true) closeSkip();
        kit.sizes?.unobserve(kit.hint);
        endLives(kit.hint, info);
        clearOverlay(kit.hint);
        if (keep) {
        } else if (S.gone || why.reason === 'pinned' || why.reason === 'gone') {
          kit.hintMotion.set(false);
          unclass(kit.hint);
        } else {
          const exitCfg = motionConfigs.get(kit.hint) ?? DEFAULT_MOTION;
          const side = kit.hint.dataset.side || 'below';
          kit.hintMotion.leave(exitCfg, side, () => {
            drop(kit.hint);
            kit.hint.hidden = true;
            unclass(kit.hint);
          });
        }
        if (moved === true && delayed) {
          page.skip = true;
          page.lastHint = closing.id;
          clearTimeout(page.skipTimer);
          page.skipTimer = setTimeout(() => {
            page.skip = false;
          }, HINT_DELAY);
        }
        emitHint('hidden', closing, info, closing.id);
        return true;
      }
      function emitHint(state, h, info, from) {
        env.emit(
          host,
          'hc:hint',
          {
            state,
            id: h.id,
            kind: h.kind,
            text: h.text,
            by: info.by,
            via: info.via,
            from,
            reason: state === 'hidden' ? info.reason : null,
          },
          h.anchor,
        );
      }
      function hintCheck() {
        const h = page.hint;
        if (h?.handle !== X.handle) return;
        const n = h.anchor;
        const c = n.isConnected && n.getClientRects().length ? X.contentFor(n) : null;
        if (!c) {
          hideHint(false, goneInfo());
          return;
        }
        const sig = X.hintSig(n, c);
        if (sig === h.sig) return;
        h.sig = sig;
        h.text = cut(plainOf(c, true, 'hint'));
        fill(kit.hint, c, { pinned: false, ...X.hintSlot(n) });
        X.redescribeItem(n);
        h.place(true, true);
        startLives(kit.hint);
      }
      function checkOpen(by) {
        if (page.hint?.handle === X.handle) {
          if (page.hint.anchor.isConnected && page.hint.anchor.getClientRects().length) {
            hintCheck();
            if (page.hint?.handle === X.handle) page.hint.place(true, true);
          } else hideHint(false, goneInfo());
        }
        for (const q of X.pinsHere()) q.check(by);
      }
      function watchItem(n) {
        const View = doc.defaultView;
        if (!NAMES.standalone || typeof View?.MutationObserver !== 'function') return null;
        const seen = new View.MutationObserver((records) => {
          const ours = records.every(
            (r) =>
              r.type === 'childList' &&
              [...r.removedNodes].every(X.isRoom) &&
              [...r.addedNodes].every((x) => x.classList?.contains(X.DESC) || X.isRoom(x)),
          );
          if (!ours) checkOpen('data');
        });
        seen.observe(n, {
          attributes: true,
          attributeFilter: [
            ATTR,
            `${ATTR_PREFIX}-template`,
            `${ATTR_PREFIX}-record`,
            `${ATTR_PREFIX}-reason`,
            `${ATTR_PREFIX}-more`,
            `${ATTR_PREFIX}-more-template`,
            MORE_ON_ATTR,
            MORE_CUE_ATTR,
            X.HANDLE_ATTR,
            JOIN_ATTR,
            ARROW_ATTR,
            X.PLACE_ATTR,
          ],
          characterData: true,
          childList: true,
          subtree: true,
        });
        S.itemWatchers.add(seen);
        return () => {
          seen.disconnect();
          S.itemWatchers.delete(seen);
        };
      }
      function closeSkip() {
        page.skip = false;
        clearTimeout(page.skipTimer);
      }
      function dropKept() {
        if (page.hint || kit.hint.hidden) return;
        kit.hintMotion.set(false);
        unclass(kit.hint);
      }
      function showHint(n, how, who = 'reader') {
        if (how !== 'pointer') entries.delete(n);
        if (X.pinsHere().some((q) => q.anchor() === n)) return dropKept();
        const c = X.contentFor(n);
        if (!c) return dropKept();
        const resumed = page.skip ? (page.lastHint ?? null) : null;
        const again = page.hint?.handle === X.handle && page.hint.anchor === n;
        if (again) X.endShrunk();
        const held = how === 'command' || (again && page.hint.held === true);
        const before = again ? null : page.hint;
        const liveRect =
          !kit.hint.hidden && kit.hint.style.visibility !== 'hidden' ? kit.hint.getBoundingClientRect() : null;
        const wasHidden = kit.hint.hidden;
        if (before) before.handle.hideHint(false, { reason: 'replaced', by: who, via: how, keep: n }, true);
        const glide = page.glide;
        clearGlide();
        mountNear(kit.hint, n);
        X.looks(kit.hint, n);
        fill(kit.hint, c, { pinned: false, ...X.hintSlot(n) });
        const s = X.sideOf();
        const x = how === 'pointer' || how === 'tap' ? X.xOf(n) : null;
        const by = X.besideOf(n);
        closeSkip();
        const text = cut(plainOf(c, true, 'hint'));
        page.hint = {
          handle: X.handle,
          anchor: n,
          sig: X.hintSig(n, c),
          how,
          held,
          id: c.rec.id === undefined || c.rec.id === null || c.rec.id === '' ? null : String(c.rec.id),
          kind: c.rec.kind ?? 'row',
          text,
          delayed: c.blocks.length > 0,
          place: (restyle = true, keep = false) => {
            if (restyle) copyMarks(kit.hint, n);
            const at = X.anchorOf(n);
            const line = X.atPointer(n) ? n : null;
            const join = X.joinOf(n);
            const how = `${X.placementOf(n)}|${join}|${line ? 1 : 0}`;
            const was = keep && page.hint.spot?.how === how ? page.hint.spot : null;
            place(kit.hint, at, s, x, by, line, false, X.placementOf(n), join, n, was);
            if (was) {
              if (was.drawn) page.hint.kept = true;
            } else if (kit.hint.style.visibility !== 'hidden') {
              page.hint.spot = spotOf(kit.hint, at, n, line, how);
              if (page.hint.spot) page.hint.spot.fell = !OVERLAY_JOINS.includes(join) && joins.has(kit.hint);
            }
            if (keep) X.shrinkAway();
          },
        };
        markOpen(n, 'hint');
        kit.hintMotion.set(true);
        page.hint.place();
        const cfg = motionConfigs.get(kit.hint) ?? DEFAULT_MOTION;
        const glideFrom =
          !again && MOTION_MOVE[cfg.move] && glide && glide.anchor !== n
            ? liveRect && liveRect.width > 0
              ? liveRect
              : glide.rect
            : null;
        afterJoinDraw(kit.hint, () => kit.hintMotion.enter(null, glideFrom, wasHidden));
        startLives(kit.hint);
        kit.sizes?.observe(kit.hint);
        listenPage(doc);
        S.stopHintWatch?.();
        S.stopHintWatch = watchItem(n);
        S.seenHint?.disconnect();
        const view = doc.defaultView;
        S.seenHint =
          typeof view?.IntersectionObserver === 'function'
            ? new view.IntersectionObserver(() => {
                if (page.hint?.handle !== X.handle || page.hint.anchor !== n) return;
                if (!n.isConnected || !n.getClientRects().length) hideHint(false, goneInfo());
              })
            : null;
        S.seenHint?.observe(n);
        if (again) return;
        const info = hintWhy({ by: who, via: how }, S.lastPointer);
        emitHint('shown', page.hint, info, before ? before.id : resumed);
        if (how === 'command' && page.hint?.anchor === n) say(doc, plainOf(c, true, 'hint'), n);
      }
      function soon(n, how) {
        clearTimeout(S.timer);
        clearTimeout(S.leave);
        const c = X.contentFor(n);
        if (!c) return dropKept();
        if (page.hint?.handle === X.handle && page.hint.anchor === n) return;
        const open = page.hint?.delayed === true;
        const wait = c.blocks.length && !page.skip && !open ? delayAt(n) : 0;
        if (!wait) showHint(n, how);
        else S.timer = setTimeout(() => n.isConnected && showHint(n, how), wait);
      }
      return { closeWhy, clearGlide, canOpenNow, hideHint, checkOpen, watchItem, showHint, soon };
    }
    function input(P, S, X) {
      const { align, doc, focusAt, owner, page } = P;
      const kit = boxesOf(doc);
      const over = (e) => {
        if (e.pointerType === 'touch') return;
        if (S.shrunk && S.shrunkAt && e.clientX === S.shrunkAt[0] && e.clientY === S.shrunkAt[1]) return;
        const n = X.itemAt(e.target);
        if (!n || X.hitOwns(n)) return;
        const entered =
          !n.contains(e.relatedTarget) &&
          !X.anchorOf(n).contains(e.relatedTarget) &&
          !kit.hint.contains(e.relatedTarget);
        const open = page.hint?.handle === X.handle && page.hint.anchor === n;
        if (entered && !open && !X.pinsHere().some((q) => q.anchor() === n)) {
          const r = n.getBoundingClientRect();
          const across = r.width ? (e.clientX - r.left) / r.width : 0.5;
          entries.set(n, [across, r.height ? (e.clientY - r.top) / r.height : 0.5]);
        }
        S.hovered = true;
        clearTimeout(S.leave);
        if (page.hint?.handle === X.handle && page.hint.anchor !== n)
          X.hideHint(true, X.closeWhy('leave'), X.canOpenNow(n));
        X.soon(n, 'pointer');
      };
      const out = (e) => {
        if (e.pointerType === 'touch') return;
        if (e.pointerType === 'pen' && page.hint?.handle === X.handle && page.hint.how === 'tap') return;
        const n = X.itemAt(e.target);
        if (!n || X.hitOwns(n) || n.contains(e.relatedTarget) || X.anchorOf(n).contains(e.relatedTarget)) return;
        S.hovered = false;
        clearTimeout(S.timer);
        if (kit.hint.contains(e.relatedTarget)) return;
        S.leave = setTimeout(() => X.hideHint(true, X.closeWhy('leave')), LEAVE_MS);
      };
      const overBox = (x, y) => {
        const left = Number.parseFloat(kit.hint.style.left);
        const top = Number.parseFloat(kit.hint.style.top);
        return x >= left && x <= left + kit.hint.offsetWidth && y >= top && y <= top + kit.hint.offsetHeight;
      };
      const hintOver = (e) => {
        if (page.hint?.handle !== X.handle) return;
        if (S.shrunk && e?.clientX !== undefined && !overBox(e.clientX, e.clientY)) return;
        clearTimeout(S.leave);
        endShrunk();
        S.inHint = true;
        if (e?.clientX !== undefined) S.hintAt = [e.clientX, e.clientY];
      };
      const hintMove = (e) => {
        S.hintAt = [e.clientX, e.clientY];
      };
      function shrinkAway() {
        if (!S.inHint || !S.hintAt || S.shrunk || page.hint?.how === 'tap') return;
        const [x, y] = S.hintAt;
        if (overBox(x, y)) return;
        const away = (e) => {
          if (e.clientX === x && e.clientY === y) return;
          endShrunk();
          const n = page.hint?.handle === X.handle ? page.hint.anchor : null;
          const other = X.itemAt(e.target);
          if (n && e.pointerType !== 'touch' && !kit.hint.contains(e.target) && other && other !== n) {
            S.inHint = false;
            over(e);
            return;
          }
          if (n && kit.hint.contains(e.target)) {
            S.inHint = true;
            S.hintAt = [e.clientX, e.clientY];
            return;
          }
          S.inHint = false;
          if (
            !n ||
            e.pointerType === 'touch' ||
            X.partOf(e.target) ||
            n.contains(e.target) ||
            X.anchorOf(n).contains(e.target)
          )
            return;
          S.leave = setTimeout(() => X.hideHint(true, X.closeWhy('leave')), LEAVE_MS);
        };
        doc.addEventListener('pointermove', away, true);
        S.shrunkAt = [x, y];
        S.inHint = false;
        S.shrunk = () => doc.removeEventListener('pointermove', away, true);
      }
      function endShrunk() {
        S.shrunk?.();
        S.shrunk = null;
        S.shrunkAt = null;
      }
      const hintOut = (e) => {
        if (S.shrunk) return;
        if (page.hint?.handle !== X.handle || kit.hint.contains(e.relatedTarget) || X.partOf(e.relatedTarget)) return;
        if (e.pointerType === 'touch' || page.hint.how === 'tap') return;
        const n = page.hint.anchor;
        if (n.contains(e.relatedTarget) || X.anchorOf(n).contains(e.relatedTarget)) return;
        S.inHint = false;
        if (e.buttons & 1) {
          const stop = () => {
            doc.removeEventListener('pointerup', up, true);
            doc.removeEventListener('pointerdown', after, true);
            S.drags.delete(stop);
          };
          const after = (d) => {
            S.drags.delete(stop);
            if (!kit.hint.contains(d.target)) X.hideHint(true, X.closeWhy('outside'));
          };
          const up = (ev) => {
            S.drags.delete(stop);
            if (page.hint?.handle !== X.handle || kit.hint.contains(ev.target) || X.anchorOf(n).contains(ev.target))
              return;
            const sel = doc.getSelection?.();
            if (sel && String(sel) && kit.hint.contains(sel.anchorNode)) {
              S.drags.add(stop);
              doc.addEventListener('pointerdown', after, { capture: true, once: true });
            } else X.hideHint(true, X.closeWhy('leave'));
          };
          doc.addEventListener('pointerup', up, { capture: true, once: true });
          S.drags.add(stop);
          return;
        }
        S.leave = setTimeout(() => X.hideHint(true, X.closeWhy('leave')), LEAVE_MS);
      };
      const hintDown = (e) => {
        if (e.target.closest?.(PRESS)) e.preventDefault();
      };
      const focus = (e) => {
        const n = X.itemAt(e.target);
        const stop = typeof focusAt !== 'function' || (n && e.target === X.focusOf(n));
        if (n && stop && e.target.matches(':focus-visible')) X.soon(n, 'focus');
        else if (!n && !X.partOf(e.target)) X.hideHint(true, X.closeWhy('blur', 'focus'));
      };
      const blur = (e) => {
        clearTimeout(S.timer);
        if (page.hint?.handle !== X.handle) return;
        if (kit.hint.contains(e.relatedTarget) || X.partOf(e.relatedTarget) || S.inHint) return;
        if (S.hovered && page.hint.how === 'pointer') return;
        X.hideHint(true, X.closeWhy('blur', 'focus'));
      };
      const down = (e) => {
        S.lastPointer = e.pointerType || 'mouse';
        S.pointerX = e.clientX;
      };
      const moved = (e) => {
        if (align !== 'item') S.pointerX = e.clientX;
      };
      function disabledAt(n) {
        return (
          !!n && (n.getAttribute('aria-disabled') === 'true' || X.focusOf(n)?.getAttribute('aria-disabled') === 'true')
        );
      }
      const ACTS =
        'a[href], button, input, select, textarea, summary, [role="button"], [role="tab"], [role="link"], [role="menuitem"], [role="menuitemcheckbox"], [role="menuitemradio"], [role="option"], [role="treeitem"], [role="checkbox"], [role="radio"], [role="switch"], [contenteditable]:not([contenteditable="false"])';
      const acts = (n) => {
        const control = n.closest(ACTS) ?? (X.focusOf(n).matches(ACTS) ? X.focusOf(n) : null);
        if (!control || n.getAttribute('aria-disabled') === 'true' || control.getAttribute('aria-disabled') === 'true')
          return false;
        return !control.matches(':disabled') && !control.closest('fieldset[disabled]');
      };
      const tap = (e) => {
        const n = X.itemAt(e.target);
        if (!n) return;
        const c = X.contentFor(n);
        if (!c) return;
        if (e.detail === 0) return;
        const reasonOnly = !c.blocks.length;
        const touched = S.lastPointer !== 'mouse';
        if (!reasonOnly && (!touched || (X.canPin(n) && X.pinHow(n) !== 'manual'))) return;
        tapOn(n, touched);
      };
      function swallowClick() {
        let wait = 0;
        const off = () => {
          clearTimeout(wait);
          doc.removeEventListener('click', swallow, true);
          doc.removeEventListener('pointerdown', off, true);
          S.swallows.delete(off);
        };
        const swallow = (e) => {
          e.stopPropagation();
          e.preventDefault();
          off();
        };
        doc.addEventListener('click', swallow, true);
        doc.addEventListener('pointerdown', off, true);
        wait = setTimeout(off, 700);
        S.swallows.add(off);
      }
      function tapOn(n, touched = false) {
        clearTimeout(S.timer);
        clearTimeout(S.leave);
        const shown = page.hint?.handle === X.handle && page.hint.anchor === n;
        if (!touched) {
          if (!shown) X.showHint(n, 'pointer');
          return;
        }
        if (shown && page.hint.how === 'tap') {
          if (!acts(n)) X.hideHint(false, X.closeWhy('leave', 'tap'));
          return;
        }
        X.showHint(n, 'tap');
        if (page.hint?.handle !== X.handle || page.hint.anchor !== n) return;
        S.awayOff?.();
        const away = (ev) => {
          if (X.partOf(ev.target)) return;
          if (kit.hint.contains(ev.target)) {
            if (![...kit.hint.querySelectorAll(PRESS)].some((n) => n.getClientRects().length && !n.disabled)) {
              X.hideHint(false, X.closeWhy('outside', 'tap'));
              swallowClick();
            }
            return;
          }
          if (X.itemAt(ev.target) === n) return;
          X.hideHint(false, X.closeWhy('outside', 'tap'));
        };
        doc.addEventListener('pointerdown', away, true);
        S.awayOff = () => doc.removeEventListener('pointerdown', away, true);
      }

      const used = (e) => {
        e.preventDefault();
        e.stopPropagation();
      };
      const atFocus = () => {
        const at = doc.activeElement;
        return X.pinsHere().find((q) => q.focusAt() === at || q.box.contains(at)) ?? X.pinsHere().at(-1);
      };
      const keys = (e) => {
        if (e.isComposing || e.keyCode === 229) return;
        if (e.key === 'Escape') {
          if (page.hint?.handle === X.handle) {
            X.hideHint(false, { reason: 'escape', by: 'reader', via: 'key' });
            used(e);
          } else if (X.pinsHere().length && X.itemAt(doc.activeElement)) {
            X.closePin({ reason: 'escape', by: 'reader', via: 'key' }, false, atFocus());
            used(e);
          }
        } else if (e.key === 'Tab' && !e.shiftKey) {
          const q = X.pinsHere().find((x) => x.focusAt() === doc.activeElement);
          const stops = q ? focusables(q.box) : [];
          if (stops.length) {
            used(e);
            stops[0].focus();
          }
        }
      };
      const escapeInPart = (e) => {
        if (e.key !== 'Escape' || e.defaultPrevented || e.isComposing || e.keyCode === 229) return;
        if (!X.pinsHere().length) return;
        X.closePin({ reason: 'escape', by: 'reader', via: 'key' }, true, atFocus());
        used(e);
      };
      const tipKeys = (e) => {
        const q = X.pinsHere().find((x) => x.box === e.currentTarget);
        if (!q || e.isComposing || e.keyCode === 229) return;
        if (e.key === 'Escape') {
          if (e.defaultPrevented) return;
          used(e);
          X.closePin({ reason: 'escape', by: 'reader', via: 'key' }, true, q);
        } else if (e.key === 'Tab') {
          if (e.defaultPrevented) return;
          if (tabFrom(q, activeNow(doc), e.shiftKey)) used(e);
        }
      };
      function tabFrom(q, from, shift) {
        const stops = focusables(q.box);
        for (let i = stepFrom(stops, from, shift); i >= 0 && i < stops.length; i += shift ? -1 : 1) {
          stops[i].focus();
          if (activeNow(doc) === stops[i]) return true;
        }
        const stop = () =>
          (owner === doc.documentElement ? null : owner.querySelector('[tabindex="0"]')) ?? q.focusAt();
        const to = shift ? q.focusAt() : (q.after() ?? (q.box.parentElement?.closest(MODAL) ? stop() : null));
        if (!to) return false;
        to.focus();
        return activeNow(doc) === to;
      }
      const framed = new WeakSet();
      function watchFrames(box) {
        for (const f of deepAll(box, 'iframe')) {
          if (framed.has(f)) continue;
          framed.add(f);
          const hook = () => {
            let d = null;
            try {
              d = f.contentDocument;
            } catch {}
            d?.addEventListener?.('keydown', (e) => {
              const q = X.pinsHere().find((x) => x.box.contains(f));
              if (!q || e.key !== 'Tab' || e.defaultPrevented || e.isComposing) return;
              const own = [...d.querySelectorAll(FOCUSABLE)].filter((n) => n.tabIndex >= 0 && !n.matches(':disabled'));
              const at = d.activeElement;
              const bare = !at || at === d.body || at === d.documentElement;
              const edge = bare ? own.length === 0 || e.shiftKey : at === (e.shiftKey ? own[0] : own.at(-1));
              if (!edge) return;
              e.preventDefault();
              tabFrom(q, f, e.shiftKey);
            });
          };
          f.addEventListener('load', hook);
          hook();
        }
      }
      return {
        over,
        out,
        hintOver,
        hintMove,
        shrinkAway,
        endShrunk,
        hintOut,
        hintDown,
        focus,
        blur,
        down,
        moved,
        disabledAt,
        tap,
        tapOn,
        used,
        keys,
        escapeInPart,
        tipKeys,
        watchFrames,
      };
    }
    function pinner(P, S, X) {
      const { box, doc, focusAt, host, owner, page, selector } = P;
      const kit = boxesOf(doc);
      const pinsHere = () => page.pins.filter((q) => q.handle === X.handle);
      const pinned = () => pinsHere().at(-1)?.id ?? null;
      function emitTip(state, id, kind, reason, text, info, from, item = null, slots = []) {
        env.emit(
          host,
          'hc:tip',
          {
            state,
            id,
            kind,
            ids: page.pins.filter((q) => state !== 'closed' || q.id !== id).map((q) => q.id),
            reason,
            text,
            by: info.by ?? 'host',
            from,
            via: info.via ?? null,
            slots,
          },
          item,
        );
      }
      function announce(p) {
        if (p.frame) return;
        const send = () => {
          p.frame = 0;
          if (!page.pins.includes(p)) return;
          emitTip('updated', p.id, p.kind, null, p.text, { by: 'data', via: null }, p.id, p.item(), p.slots);
        };
        const view = doc.defaultView;
        if (typeof view?.requestAnimationFrame === 'function') p.frame = view.requestAnimationFrame(send);
        else send();
      }
      function cancelFrame(p) {
        if (p.frame) doc.defaultView?.cancelAnimationFrame?.(p.frame);
        p.frame = 0;
      }
      const shutAll = (info = {}, keep = () => true) => {
        const why = { reason: info.reason ?? 'host', by: info.by ?? 'host', via: info.via ?? null };
        return pinsHere()
          .filter(keep)
          .map((q) => closePin(why, false, q))
          .includes(true);
      };
      function closePin(info = {}, refocus = false, which = null) {
        const p = which ?? pinsHere().at(-1);
        if (!p || p.handle !== X.handle || !page.pins.includes(p)) return false;
        const anchor = p.focusAt();
        page.pins.splice(page.pins.indexOf(p), 1);
        cancelFrame(p);
        p.stop();
        const hadFocus = p.box.contains(doc.activeElement);
        kit.sizes?.unobserve(p.box);
        if (p.sheet) room(p.box, false);
        endLives(p.box, { reason: info.reason ?? 'host', by: info.by ?? 'host', via: info.via ?? null });
        clearOverlay(p.box);
        const exitCfg = motionConfigs.get(p.box) ?? DEFAULT_MOTION;
        const exitSide = p.box.dataset.side || 'below';
        const finishPin = () => {
          clearShapeMarks(p.box);
          drop(p.box);
          p.box.hidden = true;
          unclass(p.box);
          for (const slot of p.box.querySelectorAll(`.${CSS}-host`)) slot.remove();
        };
        const immediate = S.gone || ['replaced', 'gone', 'below'].includes(info.reason);
        if (immediate) {
          p.motion.set(false);
          finishPin();
        } else p.motion.leave(exitCfg, exitSide, finishPin);
        emitTip('closed', p.id, p.kind, info.reason ?? 'host', p.text, info, p.id, p.item(), p.slots);
        if (refocus || hadFocus) {
          if (anchor?.isConnected) anchor.focus({ preventScroll: true });
          else if (hadFocus) {
            focusRoot(X.rootEl());
          }
        }
        return true;
      }
      const inTip = (t) => !!t.closest?.(`.${CSS}`);
      const fromTip = (e) => e.detail !== 0 && page.pressIn === true;
      const containerFor = (c) => {
        if (c == null) return null;
        const hit = c.nodeType === 1 ? X.itemAt(c) : null;
        if (c.nodeType === 1 && c.isConnected && !(hit && X.canPin(hit)) && !c.closest(`[${ATTR_PREFIX}-box]`))
          return c;
        note(
          'pin|into',
          'pin(el, { into }): into is not an element in the page outside every item that can pin and every tip; not pinned.',
        );
        return false;
      };
      function pinTo(id, info = {}, at = null) {
        const key = String(id);
        const n = at && box.contains(at) ? at : X.byId(key);
        if (!X.canPin(n)) {
          note(
            `pin|${selector}`,
            'a tip can pin only where picking is on and tooltip_pin is set; this one shows as a hint.',
          );
          return false;
        }
        let into = containerFor(info.into);
        if (into === false) return null;
        const open = pinsHere().find((q) => q.id === key);
        if (open) {
          if (info.into === undefined) return true;
          if (!into && !open.floats() && doc.documentElement.clientWidth < PHONE) {
            for (const q of page.pins.filter((x) => x !== open && x.floats())) {
              q.handle.closePin({ reason: 'replaced', by: info.by ?? 'reader', via: info.via ?? null }, false, q);
            }
          }
          return open.move(into);
        }
        const c = n ? X.contentFor(n) : null;
        if (!c?.blocks.length) return false;
        const by = info.by ?? 'reader';
        let replaced = null;
        const sheet = !into && doc.documentElement.clientWidth < PHONE;
        const out = new Set(page.pins.filter((q) => sheet && q.floats()));
        for (const q of page.pins) if (page.pins.length - out.size >= pinLimit(doc)) out.add(q);
        for (const old of out) {
          replaced ??= old;
          old.handle.closePin({ reason: 'replaced', by, via: info.via ?? null }, false, old);
        }
        const from = replaced?.handle === X.handle ? replaced.id : null;
        let hintRect = null;
        const sameHint = page.hint?.anchor === n;
        const keepsEntry =
          (info.via === 'click' && S.lastPointer === 'mouse') || (sameHint && page.hint.how === 'pointer');
        if (!keepsEntry) entries.delete(n);
        if (sameHint && !into && !kit.hint.hidden && kit.hint.style.visibility !== 'hidden') {
          hintRect = kit.hint.getBoundingClientRect();
        }
        const seed =
          sameHint && !into && page.hint.spot && !page.hint.spot.fell && (X.atPointer(n) || !X.pinBeside(n))
            ? { ...page.hint.spot }
            : null;
        if (page.hint) page.hint.handle.hideHint(false, { reason: 'pinned', by, via: info.via ?? null, keep: n });
        const rec = c.rec;
        const kind = rec.kind ?? 'row';
        const text = cut(plainOf(c));
        const name = titleOf(c) || String(rec.label ?? key);
        const s = X.sideOf();
        const x = info.via === 'click' ? X.xOf(n) : null;
        const slot = freePin(doc);
        const pbox = slot.box;
        uncap(pbox);
        let isSheet = false;
        const seat = (at = n) => {
          pbox.setAttribute('role', into ? 'region' : 'dialog');
          if (!into) {
            pbox.removeAttribute('data-side');
            return mountNear(pbox, at);
          }
          if (isSheet) room(pbox, false);
          isSheet = false;
          uncap(pbox);
          drop(pbox);
          pbox.removeAttribute('popover');
          if (pbox.parentNode !== into) into.append(pbox);
          copyMarks(pbox, at, false);
          pbox.dataset.side = 'in';
          clearShapeMarks(pbox);
          clearArrow(pbox);
          clearOverlay(pbox);
          for (const prop of ['left', 'top', 'visibility']) pbox.style.removeProperty(prop);
        };
        seat();
        X.looks(pbox, n);
        const onCopy = (code, field, block, status, via) =>
          copyText(doc, code, pbox, (ok) => {
            const item = p.item();
            env.emit(host, 'hc:copy', { id: key, kind, field, block, ok, by: 'reader', via }, item);
            status.textContent = '';
            clearTimeout(status.tipTimer);
            setTimeout(() => {
              status.textContent = labelsAt(item)[ok ? 'copied' : 'copy_failed'];
              status.tipTimer = setTimeout(() => {
                status.textContent = '';
              }, 3000);
            }, 50);
          });
        const born = doc.defaultView?.event ?? null;
        fill(pbox, c, { pinned: true, onCopy, item: n });
        pbox.setAttribute('aria-label', name);
        const close = pbox.querySelector(`.${CSS}-close`);
        const shut = (info, refocus = false) => closePin(info, refocus, p);
        const isOpen = () => page.pins.includes(p);
        const onClose = (e) => shut({ reason: 'button', by: 'reader', via: e.detail === 0 ? 'key' : 'click' }, true);
        close?.addEventListener('click', onClose);
        const offOutside = env.outside(owner, (e) => {
          const hit = X.itemAt(e.target);
          if (into || e === born || inTip(e.target) || fromTip(e) || X.partOf(e.target) || (hit && X.canPin(hit)))
            return;
          shut({ reason: 'outside', by: 'reader', via: 'click' });
        });
        const inside = (e) => {
          const hit = X.itemAt(e.target);
          if (into || e === born || (hit && X.canPin(hit)) || inTip(e.target) || fromTip(e) || X.partOf(e.target))
            return;
          if (e.target.closest?.('[data-hc-keep]')) return;
          shut({ reason: 'outside', by: 'reader', via: 'click' });
        };
        owner.addEventListener('click', inside);
        pbox.addEventListener('keydown', X.tipKeys);
        const around = n.closest('dialog');
        const entry = {
          owner,
          close: (i = {}) => shut({ reason: 'below', by: i.by ?? 'reader', via: i.via ?? null }),
        };
        const stack = around ? env.layer(doc) : null;
        stack?.push(entry);
        const onAround = () => shut({ reason: 'below', by: 'reader', via: null });
        around?.addEventListener('close', onAround);
        const onModalEscape = (e) => {
          X.used(e);
          shut({ reason: 'escape', by: 'reader', via: 'key' }, true);
        };
        const offModal = inModal(pbox, () => isOpen(), onAround, onModalEscape, n.closest(MODAL));
        let anchorEl = n;
        let marked = n;
        let clipped = false;
        let wasClamped = false;
        const view = doc.defaultView;
        const vanished = (a) => {
          if (!a?.isConnected) return true;
          if (a.getClientRects().length) return false;
          if (view?.getComputedStyle(a).display !== 'contents') return true;
          const held = doc.createRange();
          held.selectNodeContents(a);
          return !held.getClientRects().length;
        };
        const seen =
          typeof view?.IntersectionObserver === 'function'
            ? new view.IntersectionObserver((list) => {
                if (!isOpen()) return;
                const a = p.anchor();
                if (vanished(a)) {
                  shut({ reason: 'gone', by: 'data', via: null });
                  return;
                }
                clipped = !list.at(-1).isIntersecting;
                p.place();
              })
            : null;
        seen?.observe(n);
        const WATCHED = [
          ...MARKS,
          'data-hc-mode',
          'data-bs-theme',
          CLASS_ATTR,
          ANCHOR_ATTR,
          JOIN_ATTR,
          ARROW_ATTR,
          X.PLACE_ATTR,
          PRESET_ATTR,
          SET_ATTR,
          'class',
          'style',
          'hidden',
        ];
        const marks = new MutationObserver(() => {
          if (!isOpen()) return;
          if (vanished(p.anchor())) shut({ reason: 'gone', by: 'data', via: null });
          else p.place();
        });
        const watchLine = (a) => {
          marks.disconnect();
          for (let node = a; node && node.nodeType === 1; node = node.parentElement) {
            marks.observe(node, { attributes: true, attributeFilter: WATCHED });
          }
        };
        watchLine(n);
        const added =
          typeof view?.MutationObserver === 'function'
            ? new view.MutationObserver((records) => {
                const dropped = new Map();
                const put = [];
                for (const r of records) {
                  if (r.attributeName === 'tabindex' && r.oldValue === '-1' && r.target.tabIndex < 0) {
                    if (tookOff.has(r.target)) dropped.set(r.target, tookOff.get(r.target));
                    tookOff.delete(r.target);
                  }
                  for (const n of r.addedNodes) if (n.nodeType === Node.ELEMENT_NODE) put.push(n);
                }
                takeOver(put, dropped);
                offAndWatch(pbox);
              })
            : null;
        const WATCH = {
          childList: true,
          subtree: true,
          attributes: true,
          attributeOldValue: true,
          attributeFilter: ['tabindex', 'contenteditable'],
        };
        added?.observe(pbox, WATCH);
        const watched = new WeakSet();
        function offAndWatch(box) {
          stopsOff(box);
          for (const root of shadowRoots(box)) {
            if (watched.has(root)) continue;
            watched.add(root);
            added?.observe(root, WATCH);
          }
          X.watchFrames(box);
        }
        const p = {
          handle: X.handle,
          motion: slot.motion,
          unwatch: null,
          get sheet() {
            return isSheet;
          },
          id: key,
          kind,
          text,
          sig: keyOf(c),
          frame: 0,
          slots: slotsOf(c),
          owner,
          box: pbox,
          anchor: () => {
            if (!anchorEl?.isConnected) {
              const was = anchorEl;
              anchorEl = X.byId(key);
              if (anchorEl && was && anchorEl !== was && entries.has(was)) entries.set(anchorEl, entries.get(was));
              if (seen && anchorEl !== was) {
                if (was) seen.unobserve(was);
                if (anchorEl) seen.observe(anchorEl);
              }
              if (anchorEl && anchorEl !== was) {
                unmarkOpen(marked, 'pin');
                marked = anchorEl;
                markOpen(marked, 'pin');
                watchLine(anchorEl);
                p.unwatch?.();
                p.unwatch = X.watchItem(anchorEl);
              }
            }
            return anchorEl;
          },
          focusAt: () => {
            const a = p.anchor();
            return a ? X.focusOf(a) : null;
          },
          floats: () => !into,
          move: (to) => {
            into = to;
            seat(p.anchor());
            lift(pbox);
            p.place();
            return true;
          },
          item: () => (anchorEl?.isConnected ? anchorEl : n),
          after: () => {
            if (into) return nextAfter(doc, pbox);
            const stop = p.focusAt();
            const perItem = typeof focusAt === 'function' || owner === doc.documentElement;
            return nextAfter(doc, perItem && stop ? stop : owner);
          },
          spot: seed?.side ? seed : null,
          place: (restyle = true, fresh = false) => {
            const a = p.anchor();
            if (!a) return;
            if (restyle) copyMarks(pbox, a);
            if (into) return;
            const line = X.atPointer(a) ? a : null;
            const join = X.joinOf(a);
            const how = `${X.placementOf(a)}|${join}|${line ? 1 : 0}`;
            if (fresh || p.spot?.how !== how) p.spot = null;
            const clamped = place(
              pbox,
              X.anchorOf(a),
              s,
              x,
              X.pinBeside(a),
              line,
              true,
              X.placementOf(a),
              join,
              a,
              p.spot,
            );
            if (p.spot?.gone) p.spot = null;
            if (clamped) wasClamped = true;
            else if (wasClamped) {
              wasClamped = false;
              clipped = false;
            }
            if (clipped && !clamped) {
              pbox.style.visibility = 'hidden';
              clearOverlay(pbox);
            }
            marks.takeRecords();
            isSheet = pbox.dataset.side === 'sheet';
            if (isSheet && page.pins.filter((q) => q.floats()).at(-1) !== p) {
              shut({ reason: 'replaced', by: 'data', via: null });
              return;
            }
            room(pbox, isSheet && pbox.style.visibility !== 'hidden');
            if (pbox.style.visibility === 'hidden' && pbox.contains(doc.activeElement)) {
              X.focusOf(a).focus({ preventScroll: true });
              if (pbox.contains(doc.activeElement)) focusRoot(X.rootEl());
            }
          },
          check: (by) => {
            if (!isOpen()) return;
            const a = p.anchor();
            if (vanished(a)) shut({ reason: 'gone', by, via: null });
            else {
              const fresh = X.contentFor(a);
              if (!fresh?.blocks.length) {
                shut({ reason: 'gone', by: 'data', via: null });
                return;
              }
              const slots = slotsOf(fresh);
              const old = p.slots;
              const same = slots.length === old.length && slots.every((id) => old.includes(id));
              const sig = keyOf(fresh);
              if (sig !== p.sig || !same) {
                const data = { reason: 'redraw', by: 'data', via: null };
                if (!same) {
                  cancelFrame(p);
                  endLives(pbox, data);
                  emitTip('closed', key, kind, 'redraw', p.text, data, key, a, old);
                  if (!isOpen()) return;
                }
                p.sig = sig;
                p.text = cut(plainOf(fresh));
                p.slots = slots;
                fill(pbox, fresh, { pinned: true, onCopy, item: a });
                pbox.setAttribute('aria-label', titleOf(fresh) || String(fresh.rec.label ?? key));
                pbox.querySelector(`.${CSS}-close`)?.addEventListener('click', onClose);
                X.redescribeItem(a);
                if (!into) {
                  place(
                    pbox,
                    X.anchorOf(a),
                    s,
                    x,
                    X.pinBeside(a),
                    X.atPointer(a) ? a : null,
                    true,
                    X.placementOf(a),
                    X.joinOf(a),
                    a,
                    p.spot,
                  );
                }
                startLives(pbox);
                offAndWatch(pbox);
                if (same && slots.length) resizeLives(pbox, true);
                if (!same) {
                  emitTip('pinned', key, kind, null, p.text, { by: 'data', via: null }, key, a, slots);
                  if (!isOpen()) return;
                } else announce(p);
              }
              p.place();
            }
          },
          stop: () => {
            unmarkOpen(marked, 'pin');
            p.unwatch?.();
            seen?.disconnect();
            marks.disconnect();
            added?.disconnect();
            offOutside();
            owner.removeEventListener('click', inside);
            pbox.removeEventListener('keydown', X.tipKeys);
            around?.removeEventListener('close', onAround);
            offModal();
            stack?.remove(entry);
          },
        };
        page.pins.push(p);
        markOpen(n, 'pin');
        slot.motion.set(true);
        p.unwatch = X.watchItem(n);
        p.place();
        if (pbox.dataset.side === 'sheet') reveal(n, pbox);
        startLives(pbox);
        offAndWatch(pbox);
        kit.sizes?.observe(pbox);
        listenPage(doc);
        emitTip('pinned', key, kind, null, text, { by, via: info.via ?? null }, from, n, p.slots);
        say(doc, formatLabel(c.labels.pinned, { label: name }), n);
        afterJoinDraw(pbox, () =>
          slot.motion.enter(hintRect && !into && pbox.dataset.side !== 'sheet' ? hintRect : null),
        );
        return true;
      }
      return { pinsHere, pinned, shutAll, closePin, pinTo };
    }
    const JOIN_CLS = `${CSS}-join`;
    const joins = new WeakMap();
    const clampNum = (v, lo, hi) => Math.max(lo, Math.min(hi, v));
    const r1 = (n) => Math.round(n * 10) / 10;
    const entries = new WeakMap();
    function aimAlong(word, lo, hi, flip, frac) {
      const len = hi - lo;
      if (word === 'auto' && Number.isFinite(frac)) return lo + clampNum(frac, 0, 1) * len;
      if (word !== 'start' && word !== 'end') return (lo + hi) / 2;
      const inset = Math.min(len / 2, Math.min(16, Math.max(4, len * 0.15)));
      return (word === 'start') !== flip ? lo + inset : hi - inset;
    }
    function aimOf(box, anchor, item) {
      const word = cssProp(box, `${PRIV}-join-anchor`);
      const entry = entries.get(item ?? anchor) ?? null;
      return {
        word: JOIN_ANCHORS.includes(word) ? word : 'center',
        rtl: anchor.ownerDocument.defaultView.getComputedStyle(anchor).direction === 'rtl',
        entry,
      };
    }

    function svgNode(doc, tag, cls) {
      const node = doc.createElementNS(SVG_NS, tag);
      if (cls) node.setAttribute('class', cls);
      return node;
    }

    function scrollClip(el) {
      const doc = el?.ownerDocument;
      const view = doc?.defaultView;
      if (!view || !el.isConnected) return null;
      const ir = el.getBoundingClientRect();
      if (!ir.width && !ir.height) return null;
      const vw = doc.documentElement.clientWidth;
      const vh = doc.documentElement.clientHeight;
      const cx = (ir.left + ir.right) / 2;
      const cy = (ir.top + ir.bottom) / 2;
      const isScroll = (v) => v === 'auto' || v === 'scroll' || v === 'overlay';
      for (let p = el.parentElement; p && p !== doc.body && p !== doc.documentElement; p = p.parentElement) {
        const st = view.getComputedStyle(p);
        const scY = isScroll(st.overflowY);
        const scX = isScroll(st.overflowX);
        if (!scY && !scX) continue;
        const sr = p.getBoundingClientRect();
        if (sr.width < 10 || sr.height < 10) continue;
        if (sr.bottom < 0 || sr.top > vh || sr.right < 0 || sr.left > vw) return { gone: true };
        let visTop = sr.top;
        const thead = p.querySelector('thead');
        if (thead && view.getComputedStyle(thead).position === 'sticky') {
          const thr = thead.getBoundingClientRect();
          if (thr.top >= sr.top - 1 && thr.bottom < sr.bottom) visTop = Math.max(visTop, thr.bottom);
        }
        let dir = null;
        if (scY && (ir.bottom <= visTop + 1 || cy < visTop)) dir = 'up';
        else if (scY && (ir.top >= sr.bottom - 1 || cy > sr.bottom)) dir = 'down';
        else if (scX && (ir.right <= sr.left + 1 || cx < sr.left)) dir = 'left';
        else if (scX && (ir.left >= sr.right - 1 || cx > sr.right)) dir = 'right';
        if (!dir) continue;
        const x0 = clampNum(ir.left, sr.left + 4, sr.right - 4);
        const x1 = clampNum(ir.right, x0 + 2, sr.right - 2);
        const y0 = dir === 'up' ? visTop : dir === 'down' ? sr.bottom - 2 : clampNum(ir.top, visTop + 2, sr.bottom - 4);
        const y1 = dir === 'up' ? visTop + 2 : dir === 'down' ? sr.bottom : clampNum(ir.bottom, y0 + 2, sr.bottom - 2);
        const rect = { left: x0, right: x1, top: y0, bottom: y1, width: x1 - x0, height: y1 - y0 };
        return { sc: p, sr, visTop, dir, rect };
      }
      return null;
    }

    const toBox = (r) => ({
      l: r.left,
      t: r.top,
      r: r.right,
      b: r.bottom,
      w: r.width,
      h: r.height,
      cx: (r.left + r.right) / 2,
      cy: (r.top + r.bottom) / 2,
    });

    function rayEdge(rect, cx, cy, tx, ty) {
      const dx = tx - cx;
      const dy = ty - cy;
      if (!dx && !dy) return { x: cx, y: cy };
      const t = Math.min(dx ? rect.w / 2 / Math.abs(dx) : Infinity, dy ? rect.h / 2 / Math.abs(dy) : Infinity);
      return { x: cx + dx * t, y: cy + dy * t };
    }

    function chevronPath(x, y, dir) {
      if (dir === 'up') {
        return `M${r1(x - 4.5)},${r1(y + 4)} L${r1(x)},${r1(y - 3)} L${r1(x + 4.5)},${r1(y + 4)} Z`;
      }
      if (dir === 'down') {
        return `M${r1(x - 4.5)},${r1(y - 4)} L${r1(x)},${r1(y + 3)} L${r1(x + 4.5)},${r1(y - 4)} Z`;
      }
      if (dir === 'left') {
        return `M${r1(x + 4)},${r1(y - 4.5)} L${r1(x - 3)},${r1(y)} L${r1(x + 4)},${r1(y + 4.5)} Z`;
      }
      return `M${r1(x - 4)},${r1(y - 4.5)} L${r1(x + 3)},${r1(y)} L${r1(x - 4)},${r1(y + 4.5)} Z`;
    }

    function routeJoin(kind, itemRect, tipRect, clip, aim) {
      const tr = toBox(tipRect);
      let ir = toBox(itemRect);
      let chev = null;
      if (clip && !clip.gone) {
        let sx = clampNum(ir.cx, clip.sr.left + 8, clip.sr.right - 8);
        let sy =
          clip.dir === 'up'
            ? clip.visTop
            : clip.dir === 'down'
              ? clip.sr.bottom
              : clampNum(ir.cy, clip.visTop + 8, clip.sr.bottom - 8);
        if (clip.dir === 'left') sx = clip.sr.left;
        else if (clip.dir === 'right') sx = clip.sr.right;
        else if (tr.l >= clip.sr.right - 2) sx = clip.sr.right;
        else if (tr.r <= clip.sr.left + 2) sx = clip.sr.left;
        ir = { l: sx, t: sy, r: sx, b: sy, w: 0, h: 0, cx: sx, cy: sy };
        chev = { d: chevronPath(sx, sy, clip.dir), dir: clip.dir };
      }
      const word = !chev && aim ? aim.word : 'center';
      const anchored = word !== 'center' && !(word === 'auto' && !aim.entry);
      const px = anchored ? aimAlong(word, ir.l, ir.r, aim.rtl, aim.entry?.[0]) : ir.cx;
      const py = anchored ? aimAlong(word, ir.t, ir.b, false, aim.entry?.[1]) : ir.cy;
      const horiz = tr.l >= ir.r + 8 || ir.l >= tr.r + 8;
      return ROUTES[kind]({ tr, ir, chev, anchored, px, py, horiz });
    }

    const routeLine = ({ tr, ir, chev, anchored, px, py, horiz }) => {
      const clear = horiz || tr.t >= ir.b || tr.b <= ir.t;
      if (anchored && clear) {
        const right = tr.l >= ir.r;
        const below = tr.t >= ir.b;
        const p1 = horiz ? { x: right ? ir.r : ir.l, y: py } : { x: px, y: below ? ir.b : ir.t };
        const p2 = horiz
          ? { x: right ? tr.l : tr.r, y: clampNum(py, tr.t + 4, tr.b - 4) }
          : { x: clampNum(px, tr.l + 4, tr.r - 4), y: below ? tr.t : tr.b };
        return { d: `M${r1(p1.x)},${r1(p1.y)} L${r1(p2.x)},${r1(p2.y)}`, dot: null, chev };
      }
      const p1 = ir.w || ir.h ? rayEdge(ir, ir.cx, ir.cy, tr.cx, tr.cy) : { x: ir.cx, y: ir.cy };
      const p2 = rayEdge(tr, tr.cx, tr.cy, p1.x, p1.y);
      return { d: `M${r1(p1.x)},${r1(p1.y)} L${r1(p2.x)},${r1(p2.y)}`, dot: null, chev };
    };
    const bend = ({ tr, ir, chev, px, py, horiz }, pad, shift, along) => {
      if (horiz) {
        const right = tr.l >= ir.r;
        const x1 = chev ? ir.cx : right ? ir.r + pad : ir.l - pad;
        const x2 = right ? tr.l : tr.r;
        return along.across({ x1, y1: py, x2, y2: clampNum(tr.cy, tr.t + 14, tr.b - 14), right }, chev);
      }
      const below = tr.t >= ir.b;
      const y1 = chev ? ir.cy : below ? ir.b + pad : ir.t - pad;
      const x2 = clampNum(
        Math.abs(tr.cx - px) >= 12 ? tr.cx : px + (tr.cx >= px ? 1 : -1) * shift,
        tr.l + 16,
        tr.r - 16,
      );
      const y2 = below ? tr.t : tr.b;
      return along.down({ x1: px, y1, x2, y2, ym: (y1 + y2) / 2 }, chev);
    };
    const routeLeader = (c) =>
      bend(c, 3, 28, {
        across: ({ x1, y1, x2, y2 }, chev) => ({
          d: `M${r1(x1)},${r1(y1)} H${r1((x1 + x2) / 2)} V${r1(y2)} H${r1(x2)}`,
          dot: chev ? null : [r1(x1), r1(y1)],
          chev,
        }),
        down: ({ x1, y1, x2, y2, ym }, chev) => ({
          d: `M${r1(x1)},${r1(y1)} V${r1(ym)} H${r1(x2)} V${r1(y2)}`,
          dot: chev ? null : [r1(x1), r1(y1)],
          chev,
        }),
      });
    const routeCurve = (c) =>
      bend(c, 1, 32, {
        across: ({ x1, y1, x2, y2, right }, chev) => {
          const k = Math.max(18, Math.abs(x2 - x1) * 0.55) * (right ? 1 : -1);
          const c1 = `${r1(x1 + k)},${r1(y1)}`;
          const c2 = `${r1(x2 - k)},${r1(y2)}`;
          return { d: `M${r1(x1)},${r1(y1)} C${c1} ${c2} ${r1(x2)},${r1(y2)}`, dot: null, chev };
        },
        down: ({ x1, y1, x2, y2, ym }, chev) => ({
          d: `M${r1(x1)},${r1(y1)} C${r1(x1)},${r1(ym)} ${r1(x2)},${r1(ym)} ${r1(x2)},${r1(y2)}`,
          dot: null,
          chev,
        }),
      });
    const ROUTES = {
      line: routeLine,
      leader: routeLeader,
      curve: routeCurve,
    };

    function paintJoin(st) {
      const { box, anchor, item, lineRow, kind, isPin, svg, line, aim } = st;
      const doc = box.ownerDocument;
      if (box.hidden || box.style.visibility === 'hidden' || !anchor.isConnected || !box.isConnected) {
        svg.style.display = 'none';
        return;
      }
      const clip = scrollClip(anchor);
      if (clip?.gone) {
        svg.style.display = 'none';
        return;
      }
      if (clip && !isPin) {
        const page = pageOf(doc);
        if (page.hint && !page.hint.held) {
          page.hint.handle.hideHint(false, { reason: 'leave', by: 'reader', via: page.hint.how ?? 'pointer' });
          return;
        }
        svg.style.display = 'none';
        return;
      }
      const host = box.parentNode;
      if (host && st.node.parentNode !== host) host.insertBefore(st.node, box);
      if (st.node !== svg) lift(st.node);
      if (svg.style.display === 'none') svg.style.display = '';
      const ir = aimAt(item, anchor, lineRow) ?? anchor.getBoundingClientRect();
      const geom = routeJoin(kind, ir, box.getBoundingClientRect(), isPin ? clip : null, aim);
      if (geom.d !== st.lastD) {
        line.setAttribute('d', geom.d);
        st.lastD = geom.d;
      }
      if (geom.chev) {
        if (line.dataset.clamped !== 'true') line.dataset.clamped = 'true';
        if (!st.chev) {
          st.chev = svgNode(doc, 'path', `${JOIN_CLS}-chev`);
          svg.append(st.chev);
        }
        if (st.chev.getAttribute('d') !== geom.chev.d) st.chev.setAttribute('d', geom.chev.d);
        if (st.chev.dataset.dir !== geom.chev.dir) st.chev.dataset.dir = geom.chev.dir;
      } else {
        if (line.dataset.clamped) delete line.dataset.clamped;
        if (st.chev) {
          st.chev.remove();
          st.chev = null;
        }
      }
      if (geom.dot) {
        if (!st.dot) {
          st.dot = svgNode(doc, 'circle', `${JOIN_CLS}-dot`);
          svg.append(st.dot);
        }
        if (st.dot.getAttribute('r') !== String(st.dotR)) st.dot.setAttribute('r', String(st.dotR));
        if (st.dot.getAttribute('cx') !== String(geom.dot[0])) st.dot.setAttribute('cx', String(geom.dot[0]));
        if (st.dot.getAttribute('cy') !== String(geom.dot[1])) st.dot.setAttribute('cy', String(geom.dot[1]));
      } else if (st.dot) {
        st.dot.remove();
        st.dot = null;
      }
    }

    const animating = (node) => !!node.getAnimations?.().some((a) => a.playState === 'running');
    function repaintJoin(box) {
      const st = joins.get(box);
      const view = box.ownerDocument.defaultView;
      if (!st || st.raf || typeof view?.requestAnimationFrame !== 'function') return;
      st.raf = view.requestAnimationFrame(() => {
        st.raf = 0;
        if (joins.get(box) !== st || box.hidden) return;
        paintJoin(st);
        if (animating(st.box) || animating(st.anchor)) repaintJoin(box);
      });
    }
    function watchJoin(st) {
      const doc = st.box.ownerDocument;
      const view = doc.defaultView;
      if (!st.watch && typeof view?.MutationObserver === 'function') {
        st.watch = new view.MutationObserver((list) => {
          if (!list.every((r) => st.svg.contains(r.target))) repaintJoin(st.box);
        });
        const all = { subtree: true, childList: true, attributes: true, characterData: true };
        st.watch.observe(doc.documentElement, all);
      }
      if (st.seen === st.anchor || typeof view?.ResizeObserver !== 'function') return;
      st.sizes ??= new view.ResizeObserver(() => repaintJoin(st.box));
      st.sizes.disconnect();
      st.sizes.observe(st.anchor);
      st.seen = st.anchor;
    }

    function openOverlay(box, anchor, item, lineRow, kind, isPin, size) {
      const doc = box.ownerDocument;
      const view = doc.defaultView;
      let st = joins.get(box);
      if (!st) {
        const svg = svgNode(doc, 'svg', JOIN_CLS);
        svg.setAttribute('aria-hidden', 'true');
        svg.setAttribute('data-hc-keep', '');
        const line = svgNode(doc, 'path', `${JOIN_CLS}-line`);
        svg.append(line);
        st = { svg, node: svg, line, dot: null, chev: null, raf: 0, lastD: '', anim: null, cancelDraw: null };
        joins.set(box, st);
      }
      const aim = aimOf(box, anchor, item);
      Object.assign(st, { box, anchor, item, lineRow, kind, isPin, aim, dotR: Math.max(3, r1(size * 1.5)) });
      if (st.svg.dataset.join !== kind) st.svg.dataset.join = kind;
      const width = String(size);
      if (st.svg.style.getPropertyValue(`${PRIV}-join-width`) !== width)
        st.svg.style.setProperty(`${PRIV}-join-width`, width);
      const host = box.parentNode;
      if (box.hasAttribute('popover') && st.node === st.svg) {
        st.node = doc.createElement('div');
        st.node.className = `${JOIN_CLS}-layer`;
        st.node.setAttribute('popover', 'manual');
        st.node.setAttribute('data-hc-keep', '');
        st.node.append(st.svg);
      }
      watchJoin(st);
      const cs = view?.getComputedStyle(box);
      const colour = cs?.getPropertyValue(`${PRIV}-join`).trim() || cs?.borderTopColor;
      if (colour && st.svg.style.getPropertyValue(`${PRIV}-join-line`) !== colour) {
        st.svg.style.setProperty(`${PRIV}-join-line`, colour);
      }
      const layer = box.style.getPropertyValue('--hc-tip-layer').trim();
      if (layer) st.svg.style.setProperty('--hc-tip-layer', layer);
      else st.svg.style.removeProperty('--hc-tip-layer');
      paintJoin(st);
      repaintJoin(box);
    }

    function clearOverlay(box) {
      const st = joins.get(box);
      if (!st) return;
      joins.delete(box);
      if (st.raf) box.ownerDocument.defaultView?.cancelAnimationFrame?.(st.raf);
      st.cancelDraw?.();
      st.watch?.disconnect();
      st.sizes?.disconnect();
      delete box.dataset.joinDrawing;
      st.node.remove();
    }

    function joinMotionOn(box) {
      const doc = box.ownerDocument;
      if (doc.defaultView?.matchMedia?.('(prefers-reduced-motion: reduce)').matches) return false;
      const from = joins.get(box)?.anchor ?? box;
      const still = '[data-hc-motion-type="none"]';
      if (from.closest(still) || box.closest(still)) return false;
      const scale = doc.defaultView?.getComputedStyle(from).getPropertyValue('--hc-motion-scale');
      if (scale?.trim() === '0') return false;
      return !!MOTION_ENTER[(motionConfigs.get(box) ?? DEFAULT_MOTION).enter];
    }

    function afterJoinDraw(box, enter) {
      const st = joins.get(box);
      const path = st?.line;
      if (
        !path ||
        !joinMotionOn(box) ||
        typeof path.getTotalLength !== 'function' ||
        typeof path.animate !== 'function'
      ) {
        enter();
        return;
      }
      const len = path.getTotalLength();
      if (!(len > 0)) {
        enter();
        return;
      }
      st.cancelDraw?.();
      box.dataset.joinDrawing = 'true';
      path.style.strokeDasharray = `${len}`;
      let done = false;
      const finish = (runEnter) => {
        if (done) return;
        done = true;
        path.style.removeProperty('stroke-dasharray');
        delete box.dataset.joinDrawing;
        st.anim = null;
        st.cancelDraw = null;
        if (runEnter && !box.hidden) {
          enter();
          repaintJoin(box);
        }
      };
      const anim = path.animate([{ strokeDashoffset: len }, { strokeDashoffset: 0 }], {
        duration: JOIN_DRAW_MS * (MOTION_SPEEDS[(motionConfigs.get(box) ?? DEFAULT_MOTION).speed] ?? 1),
        easing: 'ease-out',
      });
      st.anim = anim;
      st.cancelDraw = () => {
        anim.cancel();
        finish(false);
      };
      anim.finished.then(
        () => finish(true),
        () => finish(false),
      );
    }

    let tipCount = 0;
    const tipNumbers = new WeakMap();
    function numberOf(node) {
      if (!tipNumbers.has(node)) {
        tipCount += 1;
        tipNumbers.set(node, tipCount);
      }
      return tipNumbers.get(node);
    }

    function reasonTips(box, { selector, when = () => true, side = 'below', host = null } = {}) {
      const t = tips(host ?? { root: box }, { box, selector, when, side, root: box });
      return Object.freeze({ hide: t.hide, destroy: t.destroy });
    }

    const ATTR = NAMES.attr;
    const BSLIB = 'bslib-tooltip > *, bslib-popover > *, [data-bs-toggle="tooltip"], [data-bs-toggle="popover"]';
    const ROW = 'tr, li, [role="row"], [role="option"]';
    const ROWS = 'table, ul, ol, [role="table"], [role="grid"], [role="treegrid"], [role="list"], [role="listbox"]';
    const REFUSED =
      'a[href], button[type="submit"], button[type="reset"], input, select, textarea, summary, label, [contenteditable]:not([contenteditable="false"])';
    const KIND = /^[a-z][a-z0-9]*(_[a-z0-9]+)*$/;
    const KIND_DEFAULT = 'element';
    function define(name, blocks) {
      if (!tipText(name)) {
        note('define', 'define(name, blocks): the name must be text.');
        return false;
      }
      tooltip({ tooltip_templates: { ...tooltip().tooltip_templates, [name]: blocks } });
      return true;
    }
    const attached = new WeakMap();
    function attach(scope = document) {
      const at = scope?.nodeType === 9 ? scope.documentElement : scope;
      if (attached.has(at)) return attached.get(at);
      const PIN_ATTR = `${ATTR_PREFIX}-pin`;
      const PIN = `[${PIN_ATTR}]`;
      const REASON = `${ATTR_PREFIX}-reason`;
      const GIVEN = '[data-reason][aria-disabled="true"], [data-reason]:disabled';
      const selector = `[${ATTR}], [${ATTR_PREFIX}-template], [${ATTR_PREFIX}-more], [${ATTR_PREFIX}-more-template], [${REASON}], ${GIVEN}, ${PIN}`;
      const ours = (n) => !(NAMES.skip && n.closest(NAMES.skip)) && !n.matches(BSLIB);
      const reasonAt = (n) => {
        const why = n.getAttribute(REASON) ?? (n.matches(GIVEN) ? n.dataset.reason : null);
        return tipText(why) ? why : null;
      };
      const idOf = (n) => n.getAttribute(`${ATTR_PREFIX}-id`) || n.id || '';
      const kindOf = (n) => {
        const kind = n.getAttribute(`${ATTR_PREFIX}-kind`);
        if (kind === null) return KIND_DEFAULT;
        if (KIND.test(kind)) return kind;
        note(
          `kind|${kind}`,
          `${ATTR_PREFIX}-kind "${kind}" must be lower-case words joined with _; the events say "${KIND_DEFAULT}".`,
        );
        return KIND_DEFAULT;
      };
      const refusal = (n) => {
        const button = n.closest('button');
        if (n.closest(REFUSED) || (button?.form && (button.type === 'submit' || button.type === 'reset')))
          return 'its click does something else';
        if (!idOf(n)) return `it has no ${ATTR_PREFIX}-id or id`;
        return null;
      };
      const pinnable = (n) => !!n?.hasAttribute(PIN_ATTR) && n.matches(selector) && ours(n) && refusal(n) === null;
      const byHand = (n) => n.getAttribute(PIN_ATTR) === 'manual';
      const picks = (n) => pinnable(n) && !byHand(n);
      const marked = new WeakSet();
      const managed = new WeakSet();
      const natives = new Set();
      const t = tips(
        { root: at },
        {
          box: at,
          selector,
          pin: (n) => pinnable(n) && (byHand(n) ? 'manual' : true),
          beside: (n) => (n.matches(ROW) ? (n.parentElement?.closest(ROWS) ?? null) : null),
          align: (n) => (n.matches(ROW) ? 'pointer' : 'item'),
          record: (n) => {
            if (!ours(n)) return null;
            let row = {};
            const raw = n.getAttribute(`${ATTR_PREFIX}-record`);
            if (raw) {
              try {
                const parsed = JSON.parse(raw);
                if (tipObject(parsed)) row = parsed;
              } catch {
                note(`record|${raw}`, `${ATTR_PREFIX}-record must be JSON: ${raw}`);
              }
            }
            const text = n.getAttribute(ATTR);
            if (tipText(text)) row = { ...row, tooltip: text };
            const name = n.getAttribute(`${ATTR_PREFIX}-template`);
            if (name && !tipText(text)) own.set(n, { ...(own.get(n) ?? {}), tooltip_template: name });
            const long = n.getAttribute(`${ATTR_PREFIX}-more`);
            if (tipText(long)) row = { ...row, tooltip_more: long };
            const longName = n.getAttribute(`${ATTR_PREFIX}-more-template`);
            const held = own.get(n);
            if (longName && !tipText(long)) own.set(n, { ...(held ?? {}), tooltip_more_template: longName });
            else if (held && tipOwn(held, 'tooltip_more_template')) delete held.tooltip_more_template;
            const reason = reasonAt(n);
            if (reason && n.matches(':disabled')) {
              managed.add(n);
              natives.add(n);
              if (marked.has(n)) {
                n.removeAttribute('aria-disabled');
                marked.delete(n);
              }
            } else natives.delete(n);
            if (reason && n.getAttribute('aria-disabled') !== 'true' && !managed.has(n)) {
              n.setAttribute('aria-disabled', 'true');
              marked.add(n);
            }
            if (n.hasAttribute(PIN_ATTR)) {
              const no = refusal(n);
              if (no)
                note(
                  `pin|${idOf(n)}|${no}`,
                  `${PIN_ATTR} is left out on ${idOf(n) || n.tagName}: ${no}; it shows as a hint.`,
                );
            }
            const label = labelOf(n);
            return { id: idOf(n), kind: kindOf(n), label, row, index: 0, reason, reason_prefix: true };
          },
        },
      );
      const h = inner.get(t);
      const pinAt = (target) => {
        const hit = target?.closest?.(PIN);
        if (hit) return hit;
        const item = h.itemAt(target);
        return item?.matches(PIN) ? item : null;
      };
      const flip = (n, via) => {
        if (h.has(idOf(n))) h.unpin(idOf(n), { reason: 'select', by: 'reader', via });
        else h.pinElement(n, { by: 'reader', via });
      };
      const onClick = (e) => {
        const n = pinAt(e.target);
        if (n && at.contains(n) && picks(n)) flip(n, e.detail === 0 ? 'key' : 'click');
      };
      const onKey = (e) => {
        if ((e.key !== 'Enter' && e.key !== ' ') || e.isComposing || e.defaultPrevented) return;
        if (e.target.matches?.('button')) return;
        const n = pinAt(e.target);
        if (!n || !at.contains(n) || !picks(n)) return;
        e.preventDefault();
        flip(n, 'key');
      };
      const blocked = (target) => {
        const n = target?.closest?.(`[${REASON}]`) ?? h.itemAt(target);
        return n && at.contains(n) && ours(n) && !managed.has(n) && tipText(n.getAttribute(REASON)) ? n : null;
      };
      const stopClick = (e) => {
        const n = blocked(e.target);
        if (!n) return;
        if (!pinnable(n)) h.away({ reason: 'outside', by: 'reader', via: e.detail === 0 ? 'key' : 'click' });
        e.preventDefault();
        e.stopPropagation();
        h.showTap(n, e.detail !== 0);
      };
      const stopKey = (e) => {
        if ((e.key !== 'Enter' && e.key !== ' ') || e.isComposing || !blocked(e.target)) return;
        e.preventDefault();
        e.stopPropagation();
      };
      const NAME_ATTRS = ['aria-label', 'aria-labelledby'];
      const reasons = new MutationObserver((seen) => {
        const records = seen.filter((r) => r.oldValue !== r.target.getAttribute(r.attributeName));
        if (!records.length) return;
        if (records.every((r) => NAME_ATTRS.includes(r.attributeName) && !h.itemAt(r.target))) return;
        for (const r of records) {
          const n = r.target;
          if (!tipText(n.getAttribute(REASON)) && marked.has(n)) {
            n.removeAttribute('aria-disabled');
            marked.delete(n);
          }
          if (!reasonAt(n)) {
            managed.delete(n);
            natives.delete(n);
          }
        }
        h.redescribe();
      });
      reasons.observe(at, {
        attributes: true,
        attributeOldValue: true,
        subtree: true,
        attributeFilter: [REASON, 'data-reason', 'aria-disabled', 'disabled', ...NAME_ATTRS],
      });
      const doc = at.ownerDocument;
      const view = doc.defaultView;
      let hit = null;
      let frame = 0;
      let lastMove = null;
      const underAt = (e) => {
        const top = doc.elementsFromPoint?.(e.clientX, e.clientY)?.[0] ?? null;
        const n = top?.closest?.(selector) ?? null;
        return { top, item: n && at.contains(n) && ours(n) && natives.has(n) && h.hitOwns(n) ? n : null };
      };
      const probe = (e) => {
        for (const n of natives) if (!n.isConnected) natives.delete(n);
        if (!natives.size && !hit) return;
        const { top, item } = underAt(e);
        if (item) {
          hit = item;
          h.hitOn(item);
        } else if (hit && !(top && boxesOf(doc).hint.contains(top))) {
          const was = hit;
          hit = null;
          h.hitOff(was);
        }
      };
      const onMove = (e) => {
        if (e.pointerType === 'touch') return;
        lastMove = e;
        if (frame) return;
        if (typeof view?.requestAnimationFrame !== 'function') probe(e);
        else
          frame = view.requestAnimationFrame(() => {
            frame = 0;
            probe(lastMove);
          });
      };
      const onOut = (e) => {
        if (e.relatedTarget || !hit) return;
        const was = hit;
        hit = null;
        h.hitOff(was);
      };
      const onUp = (e) => {
        if (e.pointerType !== 'touch' && e.pointerType !== 'pen') return;
        const { item } = underAt(e);
        if (item) h.hitTap(item, e.pointerType);
      };
      doc.addEventListener('pointermove', onMove, true);
      doc.addEventListener('pointerout', onOut, true);
      doc.addEventListener('pointerup', onUp, true);
      at.addEventListener('click', stopClick, true);
      at.addEventListener('keydown', stopKey, true);
      at.addEventListener('click', onClick);
      at.addEventListener('keydown', onKey);
      const door = Object.freeze({
        show: (el) => t.show(el),
        hide: () => t.hide(),
        pin: (el, opts) => {
          const n = h.itemAt(el);
          if (!n) {
            note('pin|item', 'pin(el): el has no tip to pin.');
            return false;
          }
          const no = n.hasAttribute(PIN_ATTR) ? refusal(n) : `it has no ${PIN_ATTR}`;
          if (no || !pinnable(n)) {
            note(`pin|${no}`, `pin(el): it cannot pin: ${no ?? "it is not one of this scope's tips"}.`);
            return false;
          }
          if (h.has(idOf(n)) && opts?.into === undefined) return true;
          const ok = h.pinElement(n, { ...pinWho(opts), into: opts?.into });
          if (ok === false && n.getAttribute('aria-disabled') !== 'true')
            note('pin|tip', 'pin(el): its tip has no content to pin.');
          return !!ok;
        },
        close: (el) => {
          const by = { reason: 'host', by: 'host', via: 'command' };
          const n = el == null ? null : h.itemAt(el);
          return el == null ? t.close(by) : !!n && h.unpin(idOf(n), by);
        },
      });
      doors.set(at, door);
      liveDoors.add(door);
      const handle = Object.freeze({
        destroy: () => {
          attached.delete(at);
          doors.delete(at);
          liveDoors.delete(door);
          reasons.disconnect();
          if (frame) view?.cancelAnimationFrame?.(frame);
          doc.removeEventListener('pointermove', onMove, true);
          doc.removeEventListener('pointerout', onOut, true);
          doc.removeEventListener('pointerup', onUp, true);
          at.removeEventListener('click', stopClick, true);
          at.removeEventListener('keydown', stopKey, true);
          at.removeEventListener('click', onClick);
          at.removeEventListener('keydown', onKey);
          t.destroy();
        },
      });
      attached.set(at, handle);
      return handle;
    }
    const doors = new WeakMap();
    const liveDoors = new Set();
    function doorFor(el, what) {
      if (el?.nodeType !== 1) {
        note(`${what}|element`, `${what}(el): el must be an element.`);
        return null;
      }
      if (!el.isConnected) {
        note(`${what}|connected`, `${what}(el): el is not in the page.`);
        return null;
      }
      for (let node = el; node; node = node.parentElement) if (doors.has(node)) return doors.get(node);
      note(`${what}|scope`, `${what}(el): el is under no scope attach() was given.`);
      return null;
    }
    const commandShow = (el) => doorFor(el, 'show')?.show(el) ?? false;
    function pinWho(o) {
      const { by = 'host', via = 'command' } = o ?? {};
      if (typeof (o ?? {}) === 'object' && /^(reader|host)$/.test(by) && /^(click|key|command)$/.test(via))
        return { by, via };
      note('pin|who', 'pin(el, { by, via }): by is reader or host, via is click, key or command.');
      return { by: 'host', via: 'command' };
    }
    const commandPin = (el, opts) => doorFor(el, 'pin')?.pin(el, opts) ?? false;
    const commandHide = () => [...liveDoors].map((d) => d.hide()).includes(true);
    const commandClose = (el) =>
      el == null ? [...liveDoors].map((d) => d.close()).includes(true) : (doorFor(el, 'close')?.close(el) ?? false);

    return Object.freeze({
      tips,
      reasonTips,
      tooltip,
      define,
      attach,
      show: commandShow,
      hide: commandHide,
      pin: commandPin,
      close: commandClose,
      block,
      host,
      slotButtons,
      register,
      blocks: () => [...registry].map(([type, { shape, native }]) => ({ type, shape, native })),
      contentOf,
      plainOf,
      groupDepth: GROUP_DEPTH,
      settingsAt,
      placements: [...PLACEMENTS],
      joins: [...JOINS],
      anchors: [...ANCHORS],
      presets: [...Object.keys(PRESET_TEXT), PRESET_NONE],
      moreOn: [...MORE_ON],
      moreCue: [...MORE_CUE],
    });
  }

  const engine = createTipEngine({
    emit: (host, type, detail, item) => {
      const at = item?.isConnected ? item : host.root?.isConnected ? host.root : (item ?? host.root)?.ownerDocument;
      at?.dispatchEvent(new CustomEvent(type, { bubbles: true, detail }));
    },
    markdown,
    num,
    format: format_number,
    layer: () => null,
    motion: (el) => {
      let active = null;
      let token = 0;
      let onLeave = null;
      let onClean = null;
      const mq = el.ownerDocument.defaultView?.matchMedia?.('(prefers-reduced-motion: reduce)');
      const info = {
        travel: 1,
        size: 1,
        duration: (_tier, ms) => ms,
        ease: (_key, curve) => curve,
      };
      const stop = () => {
        token += 1;
        const a = active;
        const clean = onClean;
        active = null;
        onLeave = null;
        onClean = null;
        el.style.pointerEvents = '';
        clean?.();
        a?.cancel?.();
      };
      mq?.addEventListener?.('change', (e) => {
        if (!e.matches || !active) return;
        if (onLeave) {
          const done = onLeave;
          stop();
          done();
        } else stop();
      });
      const run = (spec, opts, onDone) => {
        stop();
        if (el.hidden || !el.isConnected || typeof el.animate !== 'function') {
          onDone?.();
          return;
        }
        const plan = spec?.({ ...info, reduced: !!mq?.matches });
        if (!plan) {
          onDone?.();
          return;
        }
        if (plan.origin) el.style.transformOrigin = plan.origin;
        if (onDone) el.style.pointerEvents = 'none';
        const myToken = ++token;
        onLeave = onDone ?? null;
        onClean = plan.done ?? null;
        const a = el.animate(plan.frames, {
          ...opts,
          duration: plan.duration,
          easing: plan.easing,
          direction: plan.direction ?? 'normal',
          delay: plan.delay ?? 0,
        });
        active = a;
        const done = () => {
          if (token !== myToken) return;
          active = null;
          onLeave = null;
          const clean = onClean;
          onClean = null;
          el.style.pointerEvents = '';
          clean?.();
          onDone?.();
          if (onDone) {
            try {
              a.cancel();
            } catch {}
          }
        };
        a.finished.then(done, done);
      };
      return {
        set: (open) => {
          stop();
          el.hidden = !open;
        },
        quiet: (open) => {
          stop();
          el.hidden = !open;
        },
        enter: (spec) => run(spec, { fill: 'backwards' }),
        leave: (spec, onDone) => run(spec, { fill: 'both' }, onDone),
      };
    },
    outside: (root, fn) => {
      const doc = root.ownerDocument ?? document;
      doc.addEventListener('click', fn);
      return () => doc.removeEventListener('click', fn);
    },
  });
  const GLOBAL = 'Hovercraft';
  const MEMBER = /^[a-z][a-zA-Z0-9]*$/;
  const api = {};
  const addMember = (name, value) => {
    Object.defineProperty(api, name, { value, enumerable: true, writable: false, configurable: false });
  };
  const register = (name, member) => {
    if (typeof name !== 'string' || !MEMBER.test(name)) {
      throw new Error(`${GLOBAL}.register: "${String(name)}" must match ^[a-z][a-zA-Z0-9]*$.`);
    }
    if (name in api) {
      throw new Error(`${GLOBAL}.register: "${name}" is already registered on ${GLOBAL}.`);
    }
    addMember(name, member);
    return member;
  };
  for (const [name, value] of Object.entries({
    version: VERSION,
    define: engine.define,
    attach: engine.attach,
    tooltip: engine.tooltip,
    block: engine.block,
    host: engine.host,
    slotButtons: engine.slotButtons,
    show: engine.show,
    hide: engine.hide,
    pin: engine.pin,
    close: engine.close,
    register,
  })) {
    addMember(name, value);
  }
  window.Hovercraft = api;
})();
