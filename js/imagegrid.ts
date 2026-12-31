/* Copyright (C) 2013 Iustin Pop

This program is free software: you can redistribute it and/or modify
it under the terms of the GNU Affero General Public License as published by
the Free Software Foundation, either version 3 of the License, or
(at your option) any later version.

This program is distributed in the hope that it will be useful,
but WITHOUT ANY WARRANTY; without even the implied warranty of
MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
GNU Affero General Public License for more details.

You should have received a copy of the GNU Affero General Public License
along with this program.  If not, see <http://www.gnu.org/licenses/>.

*/

// The image grid's entry point: sets up the grid (js/grid.ts) once the
// page is ready.

import Modal from 'bootstrap/js/dist/modal.js';
import { setupImageGrid } from './grid';
import { setupLiveUpdates } from './live-update';
import { showPageNotices } from './notices';
import { notify } from './notify-toast';
import { whenReady } from './ready';
import { setupRescanForms } from './rescan';
import { setupShortcuts } from './shortcuts';
import { setupSearchSuggestions } from './suggest';

// Only two parts of Bootstrap, as the page doesn't use the others: the
// toasts, for the notifications (see js/notify-toast.ts), and the dialog,
// for the list of the keys.
showPageNotices(notify);
setupRescanForms({ notify });
setupSearchSuggestions();
setupShortcuts({ notify, helpModal: (element) => new Modal(element) });
setupLiveUpdates(document, { notify });

whenReady(() => setupImageGrid());
