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

// Shows notifications as Bootstrap toasts, as js/notify.ts does, but
// loading only Bootstrap's toast component, for pages that don't load
// all of Bootstrap (the image grid): its main bundle can't be reduced to
// the components used. Not for pages loading all of Bootstrap, which
// would then have two copies of the toasts' code, each handling the
// close buttons.

// With the extensions, as the unit tests run this file directly in Node.
import Toast from 'bootstrap/js/dist/toast.js';
import { type ToastKind, showToast } from './toast.ts';

/** Shows a transient notification. */
export function notify(text: string, kind: ToastKind): void {
  showToast((element, options) => new Toast(element, options), text, kind);
}
