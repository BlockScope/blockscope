// The script of the plain CV at /cv: the pen geometry first, so that it is on
// the window before Datastar scans the page and evaluates the expressions in
// the overlay's data-* attributes, then Datastar itself.
import * as pen from './pen.mjs';

window.pen = pen;

import './vendor/datastar.js';
