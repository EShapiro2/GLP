/* The UI packages a UI style may name (GPM, the tech report "GLP Package Manager"): "Board IS DRAWN BY chess-board",
 * "Ply IS PICKED ON chess-board FROM Board", "Sum IS PICKED ON tens".  They are the packages of the store beside the
 * UI structures, programs/gce/ui/store, which the app's bundle carries to the device's store; each draws a value
 * on a canvas and turns taps on it into a value, as WebAssembly the device runs.  Read here from each package's
 * manifest: what it draws and what it picks, and so whether it picks a number or a text, which the UI style's
 * checker holds against the place it picks for.  A package file is GPKG, a format byte, the manifest's length
 * (four bytes, big-endian), the manifest's canonical JSON, then the code (packages/lib/src/package.dart).
 */
const fs = require('fs'), path = require('path');
const STORE = path.join(__dirname, '..', 'store', 'packages');
const NUMBER = ['Integer', 'Real'];
const packages = {};
for (const f of fs.existsSync(STORE) ? fs.readdirSync(STORE).sort() : []) {
  if (!f.endsWith('.gpkg')) continue;
  const b = fs.readFileSync(path.join(STORE, f));
  if (b.toString('latin1', 0, 4) !== 'GPKG') continue;
  const m = JSON.parse(b.toString('utf8', 9, 9 + b.readUInt32BE(5)));
  if (m.kind !== 'ui') continue;
  const picks = m.picks || m.draws;
  packages[m.name] = {kind: NUMBER.includes(picks) ? 'number' : 'text', draws: m.draws, picks, hash: f.slice(0, -5)};
}
module.exports = packages;
