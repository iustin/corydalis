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

// PageBasic bundle: most pages, including those with sortable tables.
import 'bootstrap';
import { Modal } from 'bootstrap';
import { setupEventDraft } from './event-draft';
import { setupFlagActions } from './flag-actions';
import { setupFolderPage } from './folder';
import { setupFolderFilters } from './folders';
import { setupLiveUpdates } from './live-update';
import { showPageNotices } from './notices';
import { notify } from './notify';
import { setupRescanForms } from './rescan';
import { setupShortcuts } from './shortcuts';
import { setupSearchSuggestions } from './suggest';
import { setupSortableTables } from './tablesort';

showPageNotices(notify);
setupRescanForms({ notify });
setupSearchSuggestions();
setupShortcuts({ notify, helpModal: (element) => new Modal(element) });
setupFlagActions(notify);
// The tables first: the folders list marks the rows that its table is
// to leave out and tells it so with an event, which the table should
// already listen for.
setupSortableTables();
setupFolderFilters();
// After the tables too: the list of a folder's pictures is scrolled by
// its rows as the table has put them.
setupFolderPage();
setupLiveUpdates(document, { notify });
setupEventDraft(notify);
