// KeyboardEvent -> the core's key notation. Pure: no DOM, no state, so it is
// tested outside the browser (tests/page/keys-test.mjs) and the page only
// borrows it when a key arrives.
//
// The notation is the core's (core/keys.rkt): "C-x", "M-x", "escape", "space",
// "中". A single character is text, a modifier prefix makes it a chord.

const NAMED = {
  Escape: 'escape', Enter: 'return', Tab: 'tab', Backspace: 'backspace',
  Delete: 'delete', ArrowUp: 'up', ArrowDown: 'down', ArrowLeft: 'left',
  ArrowRight: 'right', Home: 'home', End: 'end', ' ': 'space',
  PageUp: 'pageup', PageDown: 'pagedown', Insert: 'insert'
};

function keySpec(event) {
  // Command on macOS plays the role Control does elsewhere, so both fold into
  // one prefix — never "C-C-x" when a platform sets both flags.
  const chord = (event.ctrlKey || event.metaKey ? 'C-' : '') + (event.altKey ? 'M-' : '');
  if (NAMED[event.key]) return chord + NAMED[event.key];
  if (event.key.length === 1) {
    // Shift is already in the character the browser reports ("A", not "a"),
    // but a chord is spelled in lower case so "C-A" and "C-a" agree.
    if (chord && /^[A-Za-z]$/.test(event.key)) return chord + event.key.toLowerCase();
    return chord + event.key;
  }
  // Function keys and the like: no core binding, but the core should still
  // see it rather than the page guessing.
  return event.key === 'Unidentified' ? null : event.key;
}

globalThis.burinKeys = { keySpec };
