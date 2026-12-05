/* Drawing programs: how a UI style draws a value as a picture, and how a person gives a value by tapping one.
 *
 * A UI style names a program:  Board IS DRAWN BY chessboard.   Next IS PICKED ON chessboard FROM Board.
 *                              Sum IS PICKED ON tens.
 * A program knows nothing of the app and decides nothing of the contract; it answers two questions:
 *
 *   draw(V, Taps) the picture of the value V (or of nothing, when V is undefined), the taps so far marked:
 *                 {cols, cells}, each cell {sym, shade, tap}: a symbol, a shade (light, dark, on, off, hint) and the
 *                 name a tap on it gives
 *   pick(Taps, V) for the taps so far on the picture of V: {value} when they give a value, {more: true} when
 *                 one more tap is needed, {none: true} when they give nothing (the taps then start again)
 *
 * and declares the kind of value it picks, text or number, and how a value it draws is named in a sentence.
 * The renderer draws only cells, and a box to type the value always stays beside a picture to pick on, so no
 * UI style that uses a program loses an option the contract allows.  Here the programs are JavaScript, as the
 * page simulates everything else; in the app they are GLP programs, shared and installed as programs are.
 */
(function (G) {
  const PIECE = {K: '♔', Q: '♕', R: '♖', B: '♗', N: '♘', P: '♙', k: '♚', q: '♛', r: '♜', b: '♝', n: '♞', p: '♟'};
  const GLYPH = {11: '♙', 12: '♘', 13: '♗', 14: '♖', 15: '♕', 16: '♔', 21: '♟', 22: '♞', 23: '♝', 24: '♜', 25: '♛', 26: '♚'};
  const term = v => typeof v === 'string' && v.match(/^pos\(\[([\d, ]*)\], (\d+),/);
  const cells = v => { const m = term(v); if (!m) return null; const c = m[1].split(',').map(Number); return c.length === 64 ? c : null; };
  const side = v => { const m = term(v); return m ? +m[2] : 0; };
  const promotes = (c, f, t) => c[f] % 10 === 1 && (t > 55 || t < 8);
  /* the pieces a pawn of side s going to t may become: queen on t, then knight, rook and bishop inwards */
  const offered = (s, t) => { const d = t > 55 ? -8 : 8, o = {}; [5, 2, 4, 3].forEach((k, i) => { o[t + i * d] = s * 10 + k; }); return o; };
  const after = (f, t, k, v) => G.CHESS && G.CHESS.after ? G.CHESS.after(f, t, k, v) : undefined;
  const PICTURES = {
    /* chessboard.glp's twin.  A position is the text of its term as Chess-functions.glp writes it, pos([C0, ..., C63],
       Side, ...), a cell 0 or colour*10 + kind, a1 = 0 and h8 = 63, drawn with rank 8 at the top.  A tap gives its
       square, rank*8 + file: a piece of the side to move, then a square, give the position after that move; a pawn
       to the last rank asks one tap more, on the queen, knight, rook or bishop offered on its file, inwards from the
       square it goes to.  The position after a move is the page's chess engine's, G.CHESS.after(from, to, kind, v),
       which gives undefined for a move that is not legal; with no engine on the page, the taps give nothing. */
    chessboard: {
      kind: 'text', label: 'a position',
      accepts: v => !!cells(v),
      draw: (v, taps) => {
        const c = cells(v) || Array(64).fill(0), t = (taps || []).map(Number), out = [];
        const offer = t.length === 2 && promotes(c, t[0], t[1]) ? offered(side(v), t[1]) : {};
        for (let r = 7; r >= 0; r--) for (let f = 0; f < 8; f++) {
          const q = r * 8 + f, base = (r + f) % 2 ? 'light' : 'dark';
          out.push(q in offer ? {sym: GLYPH[offer[q]], shade: 'hint', tap: String(q)}
            : {sym: GLYPH[c[q]] || '', shade: t.length && t[0] === q ? 'on' : base, tap: String(q)});
        }
        return {cols: 8, frame: 'board', cells: out};
      },
      pick: (taps, v) => {
        const c = cells(v), t = taps.map(Number), s = side(v);
        if (!c) return {none: true};
        if (t.length === 1) return c[t[0]] && Math.floor(c[t[0]] / 10) === s ? {more: true} : {none: true};
        if (t[0] === t[1]) return {none: true};
        const p = promotes(c, t[0], t[1]);
        if (t.length === 2 && p) return after(t[0], t[1], 5, v) !== undefined ? {more: true} : {none: true};
        const k = t.length === 2 ? 0 : (offered(s, t[1])[t[2]] || 0) % 10;
        const w = after(t[0], t[1], k, v);
        return w === undefined ? {none: true} : {value: w};
      }
    },
    /* an amount as ten coins, 10 to 100; a tap on the n-th gives 10n, and any other amount is typed */
    tens: {
      kind: 'number', label: 'an amount',
      accepts: v => !isNaN(+v),
      draw: v => ({cols: 10, cells: Array.from({length: 10}, (_, i) => ({sym: String(10 * (i + 1)), shade: v !== undefined && +v >= 10 * (i + 1) ? 'on' : 'off', tap: String(10 * (i + 1))}))}),
      pick: taps => ({value: taps[taps.length - 1]})
    }
  };
  G.PICTURES = PICTURES;
  if (typeof module !== 'undefined') module.exports = PICTURES;
})(typeof window !== 'undefined' ? window : globalThis);
