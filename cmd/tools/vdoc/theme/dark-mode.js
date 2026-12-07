(function () {
	const html = document.querySelector('html');
	let saved = null;
	try {
		saved = localStorage.getItem('dark-mode');
	} catch (e) {}
	const media = window.matchMedia ? window.matchMedia('(prefers-color-scheme: dark)') : null;
	const apply = (dark) => html.classList.toggle('dark', dark);

	if (saved === 'true') {
		apply(true);
	} else if (saved === 'false') {
		apply(false);
	} else if (media) {
		// No choice stored yet: follow the system preference, and keep following it until the
		// user flips the switch in doc.js, which stores a choice.
		apply(media.matches);
		const onSystemChange = (event) => {
			let current = null;
			try {
				current = localStorage.getItem('dark-mode');
			} catch (e) {}
			if (current === null) {
				apply(event.matches);
			}
		};
		if (media.addEventListener) {
			media.addEventListener('change', onSystemChange);
		} else if (media.addListener) {
			media.addListener(onSystemChange);
		}
	}
})();
