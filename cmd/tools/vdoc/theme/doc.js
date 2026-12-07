(function () {
	const docnav = document.querySelector('header.doc-nav');
	const active = docnav.querySelector('li.active');
	active?.scrollIntoView({ block: 'center', inline: 'nearest' });
	setupMobileToggle();
	setupDarkMode();
	setupScrollSpy();
	setupSearch();
	setupCollapse();
	setupCodeCopy();
	setupTocGroups();
	setupPlatformSelector();
	setupBackToTop();
})();

// setupTocGroups makes a click on the name of a type in the table of contents also show its
// members, like the marker before it.
function setupTocGroups() {
	document.querySelectorAll('.doc-toc summary > a').forEach((a) =>
		a.addEventListener('click', () => {
			a.closest('details').open = true;
		}),
	);
}

function setupScrollSpy() {
	const mainContent = document.querySelector('#main-content');
	const toc = mainContent.querySelector('.doc-toc');
	const sidebar = document.querySelector('.doc-sidebar');
	if (!toc && !sidebar) {
		return;
	}
	let lastActive = null;
	let lastSidebarActive = null;
	let clickedScroll = false;
	const handleScroll = debounce(() => {
		if (clickedScroll) {
			clickedScroll = false;
			return;
		}
		if (lastActive) {
			lastActive.classList.remove('active');
		}
		// The sections that the platform selector hides have no position.
		const sections = Array.from(mainContent.querySelectorAll('section')).filter(
			(section) => section.offsetParent !== null,
		);
		for (const section of sections) {
			if (section.offsetTop >= mainContent.scrollTop) {
				const link = toc?.querySelector('a[href="#' + section.id + '"]');
				// A link in a collapsed group of the table of contents is not shown.
				if (link && link.offsetParent !== null) {
					// Set current menu link as active
					link.classList.add('active');
					const tocStart = toc.getBoundingClientRect().top + window.scrollY;
					if (link.offsetTop > toc.scrollTop + toc.clientHeight - tocStart - 16) {
						// Scroll the toc down if the active links position is below the bottom of the toc
						toc.scrollTop = link.clientHeight + link.offsetTop - toc.clientHeight + tocStart + 10;
					} else if (toc.scrollTop < 32 + tocStart) {
						// Scroll to the top of the toc if having scrolled up into the last bit
						toc.scrollTop = 0;
					} else if (link.offsetTop < toc.scrollTop) {
						// Scroll the toc up if the active links position is above the top of the toc
						toc.scrollTop = link.offsetTop - 10;
					}
				}
				lastActive = link || null;
				// Module links of the sidebar point to other pages and keep the `active` class
				// that the generator gave them. Only in-page anchors are synced here.
				if (sidebar) {
					if (lastSidebarActive) {
						lastSidebarActive.classList.remove('active');
					}
					const sideLink = sidebar.querySelector('a[href="#' + section.id + '"]');
					lastSidebarActive = sideLink && sideLink.offsetParent !== null ? sideLink : null;
					if (lastSidebarActive) {
						lastSidebarActive.classList.add('active');
					}
				}
				break;
			}
		}
	}, 10);
	mainContent.addEventListener('scroll', handleScroll);
	toc?.querySelectorAll('a').forEach((a) =>
		a.addEventListener('click', () => {
			if (lastActive) {
				lastActive.classList.remove('active');
			}
			a.classList.add('active');
			lastActive = a;
			clickedScroll = true;
		}),
	);
	sidebar?.querySelectorAll('a[href^="#"]').forEach((a) =>
		a.addEventListener('click', () => {
			if (lastSidebarActive) {
				lastSidebarActive.classList.remove('active');
			}
			a.classList.add('active');
			lastSidebarActive = a;
		}),
	);
}

// setupPlatformSelector makes the platform selector of a page documented with `-os cross` show
// only the symbols, and the declarations of them, that are available on the selected platform.
function setupPlatformSelector() {
	const select = document.querySelector('.platform-select');
	if (!select) {
		return;
	}
	const show = (platform) => {
		// The style that hid the symbols of the other platforms while the page loaded.
		document.getElementById('platform-early-style')?.remove();
		if (platform === '') {
			delete document.documentElement.dataset.platform;
		} else {
			document.documentElement.dataset.platform = platform;
		}
		document.querySelectorAll('[data-platforms]').forEach((el) => {
			el.hidden = platform !== '' && !el.dataset.platforms.split(' ').includes(platform);
		});
		// The links of the table of contents, and of the symbols in the navigation of a page of
		// one module, are checked from the last one, so that an entry is only hidden with its
		// target when none of the entries inside it, like the methods of a type, are shown.
		const links = document.querySelectorAll(
			'.doc-toc a[href^="#"], header.doc-nav .content a[href^="#"]',
		);
		Array.from(links)
			.reverse()
			.forEach((a) => {
				const target = document.getElementById(decodedHash(a.hash));
				const li = a.closest('li');
				li.hidden =
					!!target && !!target.closest('[hidden]') && !li.querySelector('li:not([hidden])');
			});
	};
	let saved = '';
	try {
		saved = localStorage.getItem('vdoc-platform') || '';
	} catch (e) {}
	if (saved !== '' && Array.from(select.options).some((option) => option.value === saved)) {
		select.value = saved;
		show(saved);
	}
	select.addEventListener('change', () => {
		keepReadingPosition(() => show(select.value));
		try {
			localStorage.setItem('vdoc-platform', select.value);
		} catch (e) {}
	});
	// A link to a symbol of another platform, like from the search, shows the symbols of all of
	// them, instead of nothing. It does not change the platform that is kept for the other pages.
	const showLinkTarget = () => {
		const target = location.hash && document.getElementById(decodedHash(location.hash));
		if (target && target.closest('[hidden]')) {
			select.value = '';
			show('');
			target.scrollIntoView();
		}
	};
	showLinkTarget();
	window.addEventListener('hashchange', showLinkTarget);
}

// keepReadingPosition runs `change`, which shows or hides sections, and then scrolls so that the
// section at the top of the view stays where it was. When that section is hidden, the next one
// that is shown takes its place.
function keepReadingPosition(change) {
	const mainContent = document.querySelector('#main-content');
	const scroller =
		mainContent.scrollHeight > mainContent.clientHeight ? mainContent : document.scrollingElement;
	const viewTop = scroller === mainContent ? mainContent.getBoundingClientRect().top : 0;
	// The innermost sections, like the constants of a group, are the ones that are read.
	const sections = Array.from(document.querySelectorAll('.doc-content section')).filter(
		(section) => !section.querySelector('section'),
	);
	const shown = (section) => !section.closest('[hidden]');
	const i = sections.findIndex(
		(section) => shown(section) && section.getBoundingClientRect().bottom > viewTop,
	);
	if (i < 0) {
		change();
		return;
	}
	const top = sections[i].getBoundingClientRect().top;
	change();
	const anchor = sections.slice(i).find(shown);
	if (anchor) {
		// The section that takes the place of a hidden one is shown from its start.
		const target = anchor === sections[i] ? top : Math.max(top, viewTop);
		scroller.scrollTop += anchor.getBoundingClientRect().top - target;
	}
}

// decodedHash returns the id that the fragment `hash` of a link, like `#Vec4.%`, leads to. A `%`
// that does not encode a character, like in the name of an operator, is kept as it is.
function decodedHash(hash) {
	try {
		return decodeURIComponent(hash.slice(1));
	} catch (e) {
		return hash.slice(1);
	}
}

// closeMobileMenu collapses the navigation drawer opened by the hamburger button.
function closeMobileMenu() {
	const docNav = document.querySelector('header.doc-nav');
	if (!docNav || docNav.classList.contains('hidden')) {
		return;
	}
	docNav.classList.add('hidden');
	const content = docNav.querySelector('.content');
	if (content) {
		content.classList.add('hidden');
		content.classList.remove('show');
	}
}

function setupMobileToggle() {
	const docNav = document.querySelector('header.doc-nav');
	// A link in the navigation drawer is a navigation action, so collapse the drawer.
	const dismiss = (ev) => {
		if (ev.target.closest('a')) {
			closeMobileMenu();
		}
	};
	docNav?.querySelector('.content')?.addEventListener('click', dismiss);
	document.querySelector('.doc-sidebar')?.addEventListener('click', dismiss);
	const toggle = document.getElementById('toggle-menu');
	if (!toggle) {
		return;
	}
	toggle.addEventListener('click', () => {
		docNav.classList.toggle('hidden');
		const content = docNav.querySelector('.content');
		if (content) {
			content.classList.toggle('hidden');
			content.classList.toggle('show');
		}
	});
}

function setupDarkMode() {
	const html = document.querySelector('html');
	const darkModeToggle = document.getElementById('dark-mode-toggle');
	if (!darkModeToggle) {
		return;
	}
	const sync = () =>
		darkModeToggle.setAttribute('aria-checked', String(html.classList.contains('dark')));
	sync();
	darkModeToggle.addEventListener('click', () => {
		html.classList.toggle('dark');
		const isDarkModeEnabled = html.classList.contains('dark');
		try {
			localStorage.setItem('dark-mode', String(isDarkModeEnabled));
		} catch (e) {}
		sync();
	});
}

// scoreMatch scores a text against a query: exact > prefix > word prefix > substring > fuzzy
// subsequence > small typo. It returns -1 when nothing matches.
function scoreMatch(text, query, allowFuzzy = true) {
	const value = (text || '').toLowerCase();
	const q = query.toLowerCase().trim();
	if (!q) {
		return -1;
	}
	if (value === q) {
		return 100;
	}
	if (value.startsWith(q)) {
		return 80;
	}
	for (const word of value.split(/[^a-z0-9_]+/)) {
		if (word.startsWith(q)) {
			return 60;
		}
	}
	if (value.includes(q)) {
		return 40;
	}
	if (!allowFuzzy || q.length < 3) {
		// Short queries, and long descriptions, would match almost everything fuzzily.
		return -1;
	}
	return fuzzyScore(value, q);
}

// fuzzyScore matches a query as a subsequence of the text, rewarding contiguous runs and word
// starts, then falls back to a one- or two-edit match for typos. Fuzzy scores stay below 40 so
// they never outrank a plain substring match.
function fuzzyScore(value, q) {
	let vi = 0;
	let qi = 0;
	let gaps = 0;
	let streak = 0;
	let longest = 0;
	let wordStarts = 0;
	for (; qi < q.length && vi < value.length; vi++) {
		const c = value[vi];
		if (c === q[qi]) {
			qi++;
			streak++;
			if (streak > longest) {
				longest = streak;
			}
			if (vi === 0 || !/[a-z0-9_]/.test(value[vi - 1])) {
				wordStarts++;
			}
		} else {
			if (streak > 0) {
				gaps++;
			}
			streak = 0;
		}
	}
	let best = -1;
	if (qi === q.length) {
		const density = q.length / value.length;
		best = Math.min(35, Math.round(10 + 18 * longest + 10 * wordStarts - 5 * gaps + 10 * density));
	}
	const typo = typoScore(value, q);
	return Math.max(best, typo);
}

// typoScore allows a misspelled query to match a word of the text with at most two edits.
function typoScore(value, q) {
	const limit = q.length >= 7 ? 2 : 1;
	let best = -1;
	for (const word of value.split(/[^a-z0-9_]+/)) {
		if (Math.abs(word.length - q.length) > limit) {
			continue;
		}
		const distance = boundedEditDistance(word, q, limit);
		if (distance <= limit) {
			const score = 30 - distance * 9;
			if (score > best) {
				best = score;
			}
		} else if (hasSingleTransposition(word, q)) {
			// A swapped pair of letters is one typo, not two edits.
			if (21 > best) {
				best = 21;
			}
		}
	}
	return best;
}

// hasSingleTransposition reports whether two equal-length words differ by one swapped pair.
function hasSingleTransposition(a, b) {
	if (a.length !== b.length) {
		return false;
	}
	let diff = 0;
	for (let i = 0; i < a.length; ) {
		if (a[i] === b[i]) {
			i++;
			continue;
		}
		if (i + 1 >= a.length || a[i] !== b[i + 1] || a[i + 1] !== b[i]) {
			return false;
		}
		diff++;
		if (diff > 1) {
			return false;
		}
		i += 2;
	}
	return diff === 1;
}

// boundedEditDistance computes the Levenshtein distance, stopping once it exceeds the limit.
function boundedEditDistance(a, b, limit) {
	if (Math.abs(a.length - b.length) > limit) {
		return limit + 1;
	}
	let prev = [];
	let curr = [];
	for (let j = 0; j <= b.length; j++) {
		prev[j] = j;
	}
	for (let i = 1; i <= a.length; i++) {
		curr[0] = i;
		let rowMin = curr[0];
		for (let j = 1; j <= b.length; j++) {
			const cost = a[i - 1] === b[j - 1] ? 0 : 1;
			curr[j] = Math.min(prev[j] + 1, curr[j - 1] + 1, prev[j - 1] + cost);
			if (curr[j] < rowMin) {
				rowMin = curr[j];
			}
		}
		if (rowMin > limit) {
			return limit + 1;
		}
		[prev, curr] = [curr, prev];
	}
	return prev[b.length];
}

// scoreResult ranks a title above a description, while still letting a strong description match
// beat a weak title match.
function scoreResult(title, description, query) {
	return Math.max(
		scoreMatch(title, query) * 2,
		Math.max(scoreMatch(description, query, false), typoScore(description, query)),
	);
}

// collectResults ranks modules and symbols together, using the arrays of search_index.js.
function collectResults(query) {
	const results = [];
	for (const [i, title] of searchModuleIndex.entries()) {
		const data = searchModuleData[i]; // [description, link]
		const score = scoreResult(title, data[0], query);
		if (score >= 0) {
			results.push({ score, badge: 'module', description: data[0], link: data[1], title });
		}
	}
	for (const [i, title] of searchIndex.entries()) {
		const data = searchData[i]; // [badge, description, link, prefix]
		const fullTitle = data[3] + ' ' + title;
		const score = scoreResult(fullTitle, data[1], query);
		if (score >= 0) {
			results.push({
				score,
				badge: data[0],
				description: data[1],
				link: data[2],
				title: fullTitle,
			});
		}
	}
	results.sort((a, b) => b.score - a.score || (a.title < b.title ? -1 : a.title > b.title ? 1 : 0));
	return results.slice(0, 40);
}

function setupSearch() {
	const searchInput = document.getElementById('search-input');
	const searchButton = document.getElementById('search-button');
	const dialog = document.getElementById('search-dialog');
	if (!searchInput || !searchButton || !dialog) {
		return;
	}
	const resultsNav = dialog.querySelector('.search');
	const mainContent = document.querySelector('#main-content');

	// The result list is kept across renders; the close button lives in the input row.
	const resultList = document.createElement('ul');
	resultList.className = 'search-results';
	resultsNav.appendChild(resultList);
	const closeButton = dialog.querySelector('.search-close');
	if (!closeButton) {
		return;
	}

	let selectedIdx = -1;
	const isOpen = () => !dialog.hidden;
	const focusables = () => {
		const items = [searchInput, closeButton];
		resultList.querySelectorAll('a.link').forEach((a) => items.push(a));
		return items;
	};
	const clearSelection = () => {
		resultList.querySelectorAll('.result.selected').forEach((el) => el.classList.remove('selected'));
		selectedIdx = -1;
	};
	const selectResult = (idx) => {
		const results = Array.from(resultList.querySelectorAll('.result'));
		if (!results.length) {
			return;
		}
		if (selectedIdx >= 0 && results[selectedIdx]) {
			results[selectedIdx].classList.remove('selected');
		}
		selectedIdx = idx;
		results[idx].classList.add('selected');
		results[idx].scrollIntoView({ block: 'nearest', inline: 'nearest' });
	};
	const openDialog = (focusInput = true) => {
		if (dialog.hidden) {
			dialog.hidden = false;
			document.body.classList.add('search-open');
			searchButton.setAttribute('aria-expanded', 'true');
		}
		if (focusInput) {
			searchInput.focus();
		}
		render(searchInput.value);
	};
	const closeDialog = (restoreToButton = true) => {
		if (dialog.hidden) {
			return;
		}
		dialog.hidden = true;
		document.body.classList.remove('search-open');
		searchButton.setAttribute('aria-expanded', 'false');
		clearSelection();
		if (restoreToButton) {
			searchButton.focus();
		} else {
			mainContent.focus({ preventScroll: true });
		}
	};

	const render = debounce((value) => {
		clearSelection();
		resultList.innerHTML = '';
		const query = value.trim().toLowerCase();
		if (query.length < 2) {
			// A query of less than two characters can display too many results.
			const status = document.createElement('li');
			status.className = 'search-status';
			status.textContent = query === ''
				? 'Start typing to search modules and symbols.'
				: 'Type at least 2 characters to search.';
			resultList.appendChild(status);
			return;
		}
		if (typeof searchIndex === 'undefined' || typeof searchModuleIndex === 'undefined') {
			// search_index.js is async and may still be loading.
			const status = document.createElement('li');
			status.className = 'search-status';
			status.textContent = 'Loading search index...';
			resultList.appendChild(status);
			return;
		}
		const results = collectResults(query);
		if (!results.length) {
			const status = document.createElement('li');
			status.className = 'search-status';
			status.textContent = 'No results for "' + value.trim() + '"';
			resultList.appendChild(status);
			return;
		}
		for (const result of results) {
			resultList.appendChild(createSearchResult(result));
		}
	}, 120);

	searchButton.addEventListener('click', () => openDialog(true));
	searchInput.addEventListener('input', (e) => render(e.target.value));
	searchInput.addEventListener('keydown', (ev) => {
		const results = Array.from(resultList.querySelectorAll('.result'));
		switch (ev.key) {
			case 'Enter':
				if (selectedIdx >= 0 && results[selectedIdx]) {
					ev.preventDefault();
					closeDialog(false);
					results[selectedIdx].querySelector('a').click();
				}
				break;
			case 'ArrowDown':
				ev.preventDefault();
				if (results.length) {
					selectResult((selectedIdx + 1) % results.length);
				}
				break;
			case 'ArrowUp':
				ev.preventDefault();
				if (results.length) {
					selectResult((selectedIdx - 1 + results.length) % results.length);
				}
				break;
			default:
				clearSelection();
		}
	});
	closeButton.addEventListener('click', () => closeDialog(true));
	// Clicking a result navigates to another page, so dismiss the modal first.
	resultList.addEventListener('click', (ev) => {
		if (ev.target.closest('a.link')) {
			closeDialog(false);
			closeMobileMenu();
		}
	});
	dialog.addEventListener('click', (ev) => {
		if (ev.target === dialog) {
			closeDialog(false);
		}
	});

	// Keyboard shortcut indicator on the header button.
	const searchKeys = document.createElement('span');
	const modifierKeyPrefix = /Mac|iPhone|iPad/.test(navigator.platform) ? '⌘' : 'Ctrl';
	searchKeys.id = 'search-keys';
	searchKeys.innerHTML = '<kbd>' + modifierKeyPrefix + '</kbd><kbd>K</kbd>';
	searchButton.appendChild(searchKeys);

	// Global shortcuts, dialog dismissal and a simple focus trap.
	document.addEventListener('keydown', (ev) => {
		if (ev.key === 'Escape' && isOpen()) {
			ev.preventDefault();
			closeDialog(true);
			return;
		}
		const typing =
			document.activeElement &&
			(document.activeElement.tagName === 'INPUT' ||
				document.activeElement.tagName === 'TEXTAREA' ||
				document.activeElement.isContentEditable);
		if ((ev.ctrlKey || ev.metaKey) && ev.key.toLowerCase() === 'k') {
			ev.preventDefault();
			openDialog(true);
		} else if (ev.key === '/' && !typing && !ev.ctrlKey && !ev.metaKey && !ev.altKey) {
			ev.preventDefault();
			openDialog(true);
		} else if (ev.key === 'Tab' && isOpen()) {
			const items = focusables();
			const index = items.indexOf(document.activeElement);
			ev.preventDefault();
			if (index === -1) {
				items[ev.shiftKey ? items.length - 1 : 0].focus();
			} else {
				const next = (index + (ev.shiftKey ? -1 : 1) + items.length) % items.length;
				items[next].focus();
			}
		}
	});

	// The ?q= URL feature: search_index.js may not have loaded yet, so retry briefly.
	const applyUrlQuery = (attempt = 0) => {
		const query = new URLSearchParams(window.location.search).get('q');
		if (!query) {
			return;
		}
		if (typeof searchIndex === 'undefined' || typeof searchModuleIndex === 'undefined') {
			if (attempt < 20) {
				setTimeout(() => applyUrlQuery(attempt + 1), 100);
			}
			return;
		}
		searchInput.value = query;
		openDialog(true);
		render(query);
	};
	applyUrlQuery();
	if (!new URLSearchParams(window.location.search).get('q')) {
		// Ensure initial keyboard navigability
		mainContent.focus({ preventScroll: true });
	}
}

function createSearchResult(data) {
	const li = document.createElement('li');
	li.classList.add('result');
	const a = document.createElement('a');
	a.href = data.link;
	a.classList.add('link');
	li.appendChild(a);
	const definition = document.createElement('div');
	definition.classList.add('definition');
	a.appendChild(definition);
	if (data.description) {
		const description = document.createElement('div');
		description.classList.add('description');
		description.textContent = data.description;
		a.appendChild(description);
	}
	const title = document.createElement('span');
	title.classList.add('title');
	title.textContent = data.title;
	definition.appendChild(title);
	const badge = document.createElement('badge');
	badge.classList.add('badge');
	badge.textContent = data.badge;
	definition.appendChild(badge);
	return li;
}

function setupCollapse() {
	const dropdownArrows = document.querySelectorAll('.dropdown-arrow');
	dropdownArrows.forEach((arrow) => {
		arrow.addEventListener('click', (e) => {
			const parent = e.target.parentElement.parentElement.parentElement;
			parent.classList.toggle('open');
		});
	});
}

function debounce(func, timeout) {
	let timer;
	return (...args) => {
		const next = () => func(...args);
		if (timer) {
			clearTimeout(timer);
		}
		timer = setTimeout(next, timeout > 0 ? timeout : 300);
	};
}

function setupCodeCopy() {
	const pres = document.querySelectorAll('pre');
	pres.forEach((pre) => {
		const button = document.createElement('button');
		button.type = 'button';
		button.className = 'copy';
		button.setAttribute('aria-label', 'Copy code');
		button.innerHTML =
			'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" width="16" height="16" fill="currentColor"><path d="M6.9998 6V3C6.9998 2.44772 7.44752 2 7.9998 2H19.9998C20.5521 2 20.9998 2.44772 20.9998 3V17C20.9998 17.5523 20.5521 18 19.9998 18H16.9998V20.9991C16.9998 21.5519 16.5499 22 15.993 22H4.00666C3.45059 22 3 21.5554 3 20.9991L3.0026 7.00087C3.0027 6.44811 3.45264 6 4.00942 6H6.9998ZM5.00242 8L5.00019 20H14.9998V8H5.00242ZM8.9998 6H16.9998V16H18.9998V4H8.9998V6Z"></path></svg>';
		const feedback = document.createElement('span');
		feedback.className = 'copy-feedback';
		feedback.setAttribute('aria-live', 'polite');
		button.appendChild(feedback);
		let resetTimer;
		const copy = async (text) => {
			try {
				if (navigator.clipboard && navigator.clipboard.writeText) {
					await navigator.clipboard.writeText(text);
					return true;
				}
			} catch (e) {}
			// Generated docs are often opened from file://, where the async API can be blocked.
			const area = document.createElement('textarea');
			area.value = text;
			area.setAttribute('readonly', '');
			area.style.position = 'fixed';
			area.style.opacity = '0';
			document.body.appendChild(area);
			area.select();
			let ok = false;
			try {
				ok = document.execCommand('copy');
			} catch (e) {}
			area.remove();
			return ok;
		};
		button.addEventListener('click', async () => {
			const code = pre.querySelector('code');
			if (!code) {
				return;
			}
			const text = Array.from(code.childNodes)
				.map((node) => node.textContent)
				.join('');
			const ok = await copy(text);
			button.classList.add('copied');
			feedback.textContent = ok ? 'Copied' : 'Copy failed';
			clearTimeout(resetTimer);
			resetTimer = setTimeout(() => {
				button.classList.remove('copied');
				feedback.textContent = '';
			}, 1200);
		});
		pre.insertAdjacentElement('afterbegin', button);
	});
}

function setupBackToTop() {
	const button = document.getElementById('back-to-top');
	const scroller = document.querySelector('#main-content');
	if (!button || !scroller) {
		return;
	}
	const update = () => button.classList.toggle('visible', scroller.scrollTop > 200);
	scroller.addEventListener('scroll', debounce(update, 50));
	update();
	button.addEventListener('click', () => {
		const reduceMotion = window.matchMedia('(prefers-reduced-motion: reduce)').matches;
		scroller.scrollTo({ top: 0, behavior: reduceMotion ? 'auto' : 'smooth' });
		scroller.focus({ preventScroll: true });
	});
}
