SKYVE.PF = function() {
	// block multiple load attempts of google/leaflet maps JS libs.
	var loadingMap = false;
	
	var getSessionHistory = function() {
		var result = sessionStorage.sessionHistory;
		if (result) {
			result = JSON.parse(result);
		}
		else {
			result = [];
		}
		return result;
	};
	
	var contentOverlayIdsByBinding = {};
	// The ids of the upload page frames whose upload action has run since they were shown (see afterActionUpload)
	var actionUploadFrameIds = {};
	var contentMarkupIdsByBinding = {};
	var contentMarkupCompanionIdsByBinding = {};
	var pageScrollLock = {
		count: 0,
		scrollX: 0,
		scrollY: 0,
		htmlOverflow: '',
		bodyOverflow: '',
		bodyPosition: '',
		bodyTop: '',
		bodyLeft: '',
		bodyWidth: '',
		bodyPaddingRight: ''
	};

	var getElement = function(element) {
		if (! element) {
			return null;
		}
		if (element.jquery) {
			return element[0] || null;
		}
		if (element.target) {
			return element.currentTarget || element.target;
		}
		if (typeof element === 'string') {
			var result = $(PrimeFaces.escapeClientId(element));
			if (result.length === 0) {
				result = $(element);
			}
			return result[0] || null;
		}
		return element;
	};

	// Shows growls from script in the push growl: the view's own growl is updated by every response, which would
	// remove them (a pushed growl, or an upload page's messages as it closes, before the refresh that follows).
	// They are added to the growls showing (keepAlive), so that neither removes the other before it is read: a growl
	// pushed by a job finishing soon after the action that started it, or an upload's messages (as SmartClient, SC-6).
	var pushGrowls = function(msgs) {
		PrimeFaces.cw('Growl', 'pushGrowl', {
			id: 'pushGrowl',
			widgetVar: 'pushGrowl',
			life: 6000,
			sticky: false,
			keepAlive: true,
			msgs: msgs
		});
	};

	var getWidgetElement = function(widgetVar) {
		var widget = window.PF ? window.PF(widgetVar) : null;
		return widget && widget.jq ? widget.jq[0] : null;
	};


	// Start of sticky header fixes
	// - keep filter inputs enabled
	// arrange across ultima/ecuador and editorial
	
	var dispatchWindowScroll = function() {
		if (typeof window.Event === 'function') {
			window.dispatchEvent(new Event('scroll'));
		}
		else {
			$(window).trigger('scroll');
		}
	};

	var getStickyDataTableWrapper = function(dataTable) {
		return dataTable.jq.children('.ui-datatable-tablewrapper').first();
	};

	// Keep the sticky header scrolled sideways by the same amount as the rows.
	var syncStickyDataTableHeaderScroll = function(dataTable) {
		var wrapper = getStickyDataTableWrapper(dataTable)[0];
		var sticky = dataTable.stickyContainer && dataTable.stickyContainer[0];
		if (wrapper && sticky && (sticky.scrollLeft !== wrapper.scrollLeft)) {
			sticky.scrollLeft = wrapper.scrollLeft;
		}
	};

	// PrimeFaces sizes the sticky header to the whole table and places it at the table's left edge.
	// When the table is wider than its scrolling wrapper, that header overhangs the grid (and the page),
	// and moves out of line with the rows once they scroll sideways.
	// So clip the header to the wrapper's visible area and scroll its contents in step with the rows.
	var alignStickyDataTableHeader = function(dataTable) {
		if ((! dataTable) || (! dataTable.jq) || (! dataTable.stickyContainer)) {
			return;
		}

		var wrapper = getStickyDataTableWrapper(dataTable);
		var sourceTable = wrapper.children('table');
		if (sourceTable.length === 0) {
			return;
		}

		var offset = wrapper.offset();
		if (! offset) {
			return;
		}

		var wrapperElement = wrapper[0];
		dataTable.stickyContainer.css({
			left: (offset.left + wrapperElement.clientLeft) + 'px',
			width: wrapperElement.clientWidth + 'px',
			overflow: 'hidden'
		});
		dataTable.stickyContainer.children('table').css('width', sourceTable.outerWidth() + 'px');
		syncStickyDataTableHeaderScroll(dataTable);
	};

	// The clipped header can't be scrolled by the user, so pass sideways wheel and trackpad scrolling
	// over the header on to the rows, and follow any scrolling the browser does itself
	// (eg focusing a filter input that is out of view).
	var bindStickyDataTableHeaderScroll = function(dataTable, namespace) {
		var wrapper = getStickyDataTableWrapper(dataTable);
		var sticky = dataTable.stickyContainer;
		if ((wrapper.length === 0) || (! sticky)) {
			return;
		}

		wrapper.on('scroll' + namespace, function() {
			syncStickyDataTableHeaderScroll(dataTable);
		});
		sticky.on('scroll' + namespace, function() {
			var wrapperElement = wrapper[0];
			if (wrapperElement.scrollLeft !== sticky[0].scrollLeft) {
				wrapperElement.scrollLeft = sticky[0].scrollLeft;
			}
		});
		// Native listener because the default action has to be cancellable (jQuery can't set passive: false)
		sticky[0].addEventListener('wheel', function(event) {
			var wrapperElement = wrapper[0];
			var deltaX = event.deltaX;
			var deltaY = event.deltaY;
			if (event.shiftKey && (! deltaX)) { // shift + mouse wheel scrolls sideways
				deltaX = deltaY;
				deltaY = 0;
			}
			if ((Math.abs(deltaX) <= Math.abs(deltaY)) ||
					(wrapperElement.scrollWidth <= wrapperElement.clientWidth)) {
				return; // vertical scrolling - let the page scroll
			}
			if (event.deltaMode === 1) { // lines
				deltaX *= 16;
			}
			else if (event.deltaMode === 2) { // pages
				deltaX *= wrapperElement.clientWidth;
			}
			wrapperElement.scrollLeft += deltaX;
			event.preventDefault();
		}, {passive: false});
	};

	var refreshStickyDataTableHeader = function(dataTable) {
		alignStickyDataTableHeader(dataTable);
		dispatchWindowScroll();
		alignStickyDataTableHeader(dataTable);
	};

	var debounceStickyDataTableHeaderRefresh = function(dataTable, delay) {
		if (! dataTable) {
			return;
		}
		if (dataTable.skyveStickyRefreshTimeout) {
			window.clearTimeout(dataTable.skyveStickyRefreshTimeout);
		}
		dataTable.skyveStickyRefreshTimeout = window.setTimeout(function() {
			dataTable.skyveStickyRefreshTimeout = null;
			refreshStickyDataTableHeader(dataTable);
		}, delay);
	};

	var scheduleStickyDataTableHeaderRefresh = function(dataTable) {
		refreshStickyDataTableHeader(dataTable);
		window.setTimeout(function() {
			refreshStickyDataTableHeader(dataTable);
		}, 0);
		window.setTimeout(function() {
			refreshStickyDataTableHeader(dataTable);
		}, 50);
		window.setTimeout(function() {
			refreshStickyDataTableHeader(dataTable);
		}, 250);
	};

	var bindStickyDataTableHeaderRefresh = function(dataTable) {
		if ((! dataTable) || dataTable.skyveStickyResizePatch) {
			return;
		}

		var namespace = '.skyveStickyHeader-' + dataTable.id.replace(/\W/g, '_');
		var refresh = function() {
			refreshStickyDataTableHeader(dataTable);
			debounceStickyDataTableHeaderRefresh(dataTable, 80);
			window.setTimeout(function() {
				refreshStickyDataTableHeader(dataTable);
			}, 250);
		};

		$(window).on('resize' + namespace + ' orientationchange' + namespace, refresh);
		bindStickyDataTableHeaderScroll(dataTable, namespace);
		$(document).on('click' + namespace, '.layout-menu-button,.menu-button,#topbar-menu-button', function() {
			refreshStickyDataTableHeader(dataTable);
			window.setTimeout(function() {
				refreshStickyDataTableHeader(dataTable);
			}, 250);
		});

		dataTable.addDestroyListener(function() {
			if (dataTable.skyveStickyRefreshTimeout) {
				window.clearTimeout(dataTable.skyveStickyRefreshTimeout);
				dataTable.skyveStickyRefreshTimeout = null;
			}
			$(window).off(namespace);
			$(document).off(namespace);
			getStickyDataTableWrapper(dataTable).off(namespace);
		});
		dataTable.skyveStickyResizePatch = true;
	};

	var patchPrimeFacesStickyDataTableFilters = function() {
		var dataTablePrototype = window.PrimeFaces &&
									PrimeFaces.widget &&
									PrimeFaces.widget.DataTable &&
									PrimeFaces.widget.DataTable.prototype;
		if ((! dataTablePrototype) || dataTablePrototype.skyveStickyFilterPatch) {
			return;
		}

		var setupStickyHeader = dataTablePrototype.setupStickyHeader;
		if (typeof setupStickyHeader !== 'function') {
			return;
		}

		dataTablePrototype.setupStickyHeader = function() {
			setupStickyHeader.apply(this, arguments);

			// PrimeFaces keeps the enabled filter controls in the sticky header and disables
			// the cloned table header filters. Triggering the sticky scroll handler immediately
			// keeps the enabled header layered over the disabled clone before the user scrolls.
			bindStickyDataTableHeaderRefresh(this);
			scheduleStickyDataTableHeaderRefresh(this);
		};
		dataTablePrototype.skyveStickyFilterPatch = true;
	};

	patchPrimeFacesStickyDataTableFilters();
	$(patchPrimeFacesStickyDataTableFilters);

	// end of sticky header fixes

	// Skyve's converters write a 12 hour time's AM and PM in English (Locale.ENGLISH), and read them in either case.
	// A PrimeFaces date picker writes and reads only the AM and PM of its user's locale (am and pm in en-AU and en-GB),
	// so it refused a typed PM and emptied itself. It takes the AM and PM of its locale settings over its user's, so
	// every locale's settings get Skyve's; their day and month names are untouched. Patched here, as this script loads
	// after PrimeFaces' core and before the date pickers are made.
	var patchPrimeFacesLocaleAmPm = function() {
		var getLocaleSettings = window.PrimeFaces && PrimeFaces.getLocaleSettings;
		if ((typeof getLocaleSettings !== 'function') || getLocaleSettings.skyveAmPmPatch) {
			return;
		}

		PrimeFaces.getLocaleSettings = function() {
			var result = getLocaleSettings.apply(this, arguments);
			if (result) {
				result.am = 'AM';
				result.pm = 'PM';
			}
			return result;
		};
		PrimeFaces.getLocaleSettings.skyveAmPmPatch = true;
	};

	patchPrimeFacesLocaleAmPm();

	// The date picker compares a typed AM or PM with its locale's exactly, so with Skyve's AM and PM it refused a typed
	// am or pm, which Skyve's converters read. Its time parse matches a typed AM or PM in either case; it still writes
	// AM and PM. The date picker's script loads after this one, so its plugin is patched once it is loaded: now if it
	// is, when the page is ready (before any value is typed), and after each ajax response (which may load it).
	var patchPrimeFacesDatePickerAmPmCase = function() {
		var datePickerPrototype = window.jQuery && $.prime && $.prime.datePicker && $.prime.datePicker.prototype;
		if ((! datePickerPrototype) || datePickerPrototype.skyveAmPmCasePatch) {
			return;
		}

		var populateTime = datePickerPrototype.populateTime;
		if (typeof populateTime !== 'function') {
			return;
		}

		datePickerPrototype.populateTime = function(value, timeString, ampm) {
			var locale = this.options && this.options.locale;
			var marker = ampm;
			if (marker && locale) {
				var upper = String(marker).toUpperCase();
				if (locale.am && (upper === String(locale.am).toUpperCase())) {
					marker = locale.am;
				}
				else if (locale.pm && (upper === String(locale.pm).toUpperCase())) {
					marker = locale.pm;
				}
			}
			return populateTime.call(this, value, timeString, marker);
		};
		datePickerPrototype.skyveAmPmCasePatch = true;
	};

	patchPrimeFacesDatePickerAmPmCase();
	$(patchPrimeFacesDatePickerAmPmCase);
	$(document).on('pfAjaxComplete', patchPrimeFacesDatePickerAmPmCase);
	
	var prepareMorph = function(source, target, options) {
		var sourceElement = getElement(source);
		var targetElement = getElement(target);
		if (! sourceElement || ! targetElement) {
			return null;
		}
		if (window.matchMedia && window.matchMedia('(prefers-reduced-motion: reduce)').matches) {
			return null;
		}

		var sourceRect = sourceElement.getBoundingClientRect();
		var targetRect = targetElement.getBoundingClientRect();
		if ((sourceRect.width <= 0) || (sourceRect.height <= 0) || (targetRect.width <= 0) || (targetRect.height <= 0)) {
			return null;
		}

		var settings = options || {};
		var originalTargetElement = targetElement;
		if (settings.ghost || targetElement.classList.contains('ui-dialog')) {
			var ghost = document.createElement('div');
			var targetStyle = window.getComputedStyle(targetElement);
			var targetZIndex = parseInt(targetStyle.zIndex, 10);
			var backgroundColor = targetStyle.backgroundColor;
			ghost.className = 'skyveMorphGhost';
			ghost.style.left = targetRect.left + 'px';
			ghost.style.top = targetRect.top + 'px';
			ghost.style.width = targetRect.width + 'px';
			ghost.style.height = targetRect.height + 'px';
			ghost.style.backgroundColor = (! backgroundColor || backgroundColor === 'rgba(0, 0, 0, 0)' || backgroundColor === 'transparent') ? '#fff' : backgroundColor;
			ghost.style.borderRadius = targetStyle.borderRadius;
			ghost.style.zIndex = isNaN(targetZIndex) ? '1000' : targetZIndex + 1;
			document.body.appendChild(ghost);
			targetElement = ghost;
			settings.endRadius = settings.endRadius || targetStyle.borderRadius;
		}

		var leftDistance = Math.min(Math.abs(sourceRect.left - targetRect.left), Math.abs(sourceRect.right - targetRect.left));
		var rightDistance = Math.min(Math.abs(sourceRect.left - targetRect.right), Math.abs(sourceRect.right - targetRect.right));
		var topDistance = Math.min(Math.abs(sourceRect.top - targetRect.top), Math.abs(sourceRect.bottom - targetRect.top));
		var bottomDistance = Math.min(Math.abs(sourceRect.top - targetRect.bottom), Math.abs(sourceRect.bottom - targetRect.bottom));
		var originX = leftDistance <= rightDistance ? 'left' : 'right';
		var originY = topDistance <= bottomDistance ? 'top' : 'bottom';
		var scaleX = Math.max(sourceRect.width / targetRect.width, 0.02);
		var scaleY = Math.max(sourceRect.height / targetRect.height, 0.02);
		var originOffsetX = originX === 'left' ? 0 : targetRect.width;
		var originOffsetY = originY === 'top' ? 0 : targetRect.height;
		var translateX = sourceRect.left - targetRect.left - (originOffsetX * (1 - scaleX));
		var translateY = sourceRect.top - targetRect.top - (originOffsetY * (1 - scaleY));

		targetElement.style.setProperty('--skyve-morph-origin', originX + ' ' + originY);
		targetElement.style.setProperty('--skyve-morph-x', translateX + 'px');
		targetElement.style.setProperty('--skyve-morph-y', translateY + 'px');
		targetElement.style.setProperty('--skyve-morph-scale-x', scaleX);
		targetElement.style.setProperty('--skyve-morph-scale-y', scaleY);
		targetElement.style.setProperty('--skyve-morph-start-radius', settings.startRadius || Math.round(Math.min(sourceRect.width, sourceRect.height) / 2) + 'px');
		if (settings.endRadius) {
			targetElement.style.setProperty('--skyve-morph-end-radius', settings.endRadius);
		}
		else {
			targetElement.style.removeProperty('--skyve-morph-end-radius');
		}
		return {
			element: targetElement,
			originalElement: originalTargetElement,
			settings: settings
		};
	};

	var morphFrom = function(source, target, options) {
		var prepared = prepareMorph(source, target, options);
		if (! prepared) {
			return;
		}
		var targetElement = prepared.element;
		var originalTargetElement = prepared.originalElement;
		var settings = prepared.settings;

		if (settings.hideTargetDuring && originalTargetElement !== targetElement) {
			originalTargetElement.style.visibility = 'hidden';
		}
		targetElement.classList.remove('skyveMorphOpening');
		void targetElement.offsetWidth;
		targetElement.classList.add('skyveMorphOpening');
		window.setTimeout(function() {
			targetElement.classList.remove('skyveMorphOpening');
			if (settings.hideTargetDuring && originalTargetElement !== targetElement) {
				originalTargetElement.style.visibility = '';
			}
			if (targetElement.classList.contains('skyveMorphGhost')) {
				targetElement.parentNode.removeChild(targetElement);
			}
		}, settings.duration || 360);
	};

	var morphWidgetFrom = function(source, widgetVar, options) {
		window.setTimeout(function() {
			morphFrom(source, getWidgetElement(widgetVar), options);
		}, 0);
	};

	var lockPageScroll = function() {
		var body = document.body;
		var documentElement = document.documentElement;
		if (! body || ! documentElement) {
			return;
		}
		if (pageScrollLock.count === 0) {
			pageScrollLock.scrollX = window.pageXOffset || documentElement.scrollLeft || body.scrollLeft || 0;
			pageScrollLock.scrollY = window.pageYOffset || documentElement.scrollTop || body.scrollTop || 0;
			pageScrollLock.htmlOverflow = documentElement.style.overflow;
			pageScrollLock.bodyOverflow = body.style.overflow;
			pageScrollLock.bodyPosition = body.style.position;
			pageScrollLock.bodyTop = body.style.top;
			pageScrollLock.bodyLeft = body.style.left;
			pageScrollLock.bodyWidth = body.style.width;
			pageScrollLock.bodyPaddingRight = body.style.paddingRight;

			var scrollbarWidth = window.innerWidth - documentElement.clientWidth;
			documentElement.style.overflow = 'hidden';
			body.style.overflow = 'hidden';
			body.style.position = 'fixed';
			body.style.top = (-pageScrollLock.scrollY) + 'px';
			body.style.left = (-pageScrollLock.scrollX) + 'px';
			body.style.width = '100%';
			if (scrollbarWidth > 0) {
				body.style.paddingRight = ((parseFloat(window.getComputedStyle(body).paddingRight) || 0) + scrollbarWidth) + 'px';
			}
		}
		pageScrollLock.count++;
	};

	var unlockPageScroll = function() {
		var body = document.body;
		var documentElement = document.documentElement;
		if (! body || ! documentElement || pageScrollLock.count === 0) {
			return;
		}
		pageScrollLock.count = Math.max(0, pageScrollLock.count - 1);
		if (pageScrollLock.count === 0) {
			documentElement.style.overflow = pageScrollLock.htmlOverflow;
			body.style.overflow = pageScrollLock.bodyOverflow;
			body.style.position = pageScrollLock.bodyPosition;
			body.style.top = pageScrollLock.bodyTop;
			body.style.left = pageScrollLock.bodyLeft;
			body.style.width = pageScrollLock.bodyWidth;
			body.style.paddingRight = pageScrollLock.bodyPaddingRight;
			window.scrollTo(pageScrollLock.scrollX, pageScrollLock.scrollY);
		}
	};

	var getContentActionMenu = function(source) {
		var menuId = source.id ? source.id.replace(/_button$/, '_menu') : null;
		var menu = menuId ? document.getElementById(menuId) : null;
		if (! menu && source.parentNode) {
			menu = $(source.parentNode).children('.skyveContentActionMenu')[0] || null;
		}
		return menu;
	};

	$(document).on('mousedown touchstart', '.skyveContentActionButton', function() {
		var menu = getContentActionMenu(this);
		$(this).data('skyveMenuWasVisible', !! (menu && $(menu).is(':visible')));
	});

	$(document).on('click', '.skyveContentActionButton', function() {
		if ($(this).data('skyveMenuWasVisible')) {
			return;
		}
		var source = this;
		window.setTimeout(function() {
			var menu = getContentActionMenu(source);
			if (menu && $(menu).is(':visible')) {
				morphFrom(source, menu, {duration: 360, endRadius: '4px', ghost: true, hideTargetDuring: true});
			}
		}, 0);
	});
	
	var getUrlParameter = function(url, name) {
		var match = new RegExp('[?&]' + name + '=([^&]*)').exec(url);
		return match ? decodeURIComponent(match[1].replace(/\+/g, ' ')) : null;
	};

	var unsanitiseBinding = function(binding) {
		return binding.replace(/\_(\d*)\_/g, '[$1]').replace(/\_/g, '.');
	};

	var getClientIdSelector = function(localId) {
		return '[id="' + localId + '"],[id$=":' + localId + '"]';
	};
	
	var getContentSelector = function(id, binding, suffix) {
		return getClientIdSelector(id ? id + '_' + binding + suffix : '_' + binding + suffix);
	};
	
	var getContentBindingCandidates = function(binding) {
		var result = [binding];
		var index = binding.lastIndexOf('_');
		if (index > -1 && index < (binding.length - 1)) {
			var suffix = binding.substring(index + 1);
			if (binding.charAt(0) === '_') {
				result.push('_' + suffix);
			}
			result.push(suffix);
		}
		return result;
	};

	var getContentElements = function(root, id, binding, suffix) {
		var bindings = getContentBindingCandidates(binding);
		var result = root.$();
		for (var i = 0, l = bindings.length; i < l; i++) {
			result = root.$(getContentSelector(id, bindings[i], suffix));
			if (result.length > 0) {
				return result;
			}
		}
		if (id) {
			for (var j = 0, m = bindings.length; j < m; j++) {
				result = root.$(getContentSelector(null, bindings[j], suffix));
				if (result.length > 0) {
					return result;
				}
			}
		}
		return result;
	};
	
	var setContentValue = function(root, id, binding, suffix, value) {
		getContentElements(root, id, binding, suffix).val(value).attr('value', value).trigger('change');
	};

	var setExactContentValue = function(root, id, binding, suffix, value) {
		var element = root.$(getContentSelector(id, binding, suffix));
		if (element.length > 0) {
			element.val(value).attr('value', value).trigger('change');
		}
	};
	
	// Show the image as a thumbnail at the size the server chose for the box (see data-skyve-preview-size)
	var setContentImageSrc = function(root, id, binding, url) {
		getContentElements(root, id, binding, '_image').each(function() {
			var image = root.$(this);
			var size = image.attr('data-skyve-preview-size');
			image.attr('src', size ? url + '&_w=' + size + '&_h=' + size : url);
		});
	};

	var clearContentAnchor = function(root, id, binding) {
		getContentElements(root, id, binding, '_link').attr('href','javascript:void(0)').text('<Empty>').attr('onclick', 'return false').off('click.skyveContentClear').on('click.skyveContentClear', function() { return false; });
	};

	var showContentVideo = function(root, id, binding, url) {
		getContentElements(root, id, binding, '_video').each(function() {
			var container = root.$(this);
			var video = container.children('video');
			if (video.length > 0) {
				video.attr('src', url);
			}
			else {
				container.append('<video controls preload="metadata" style="width:100%;height:100%;object-fit:contain" src="' + url + '"></video>');
			}
		});
	};

	var showContentVideoPlaceholder = function(root, id, binding) {
		getContentElements(root, id, binding, '_video').each(function() {
			root.$(this).children('video').remove();
		});
	};

	var setContentImagePlaceholder = function(root, id, binding, empty) {
		var image = getContentElements(root, id, binding, '_image');
		image.toggleClass('skyveContentHidden', empty);
		image.parent().toggleClass('skyveContentEmpty', empty);
	};

	var setAutoContentVisibility = function(root, id, binding, mediaKind) {
		var link = getContentElements(root, id, binding, '_link');
		link.toggleClass('skyveContentHidden', !! mediaKind && mediaKind !== 'link');

		var image = getContentElements(root, id, binding, '_image');
		var showImage = mediaKind === 'image';
		image.toggleClass('skyveContentHidden', ! showImage);
		image.parent().toggleClass('skyveContentHidden', ! showImage);
		image.parent().toggleClass('skyveContentEmpty', ! showImage);

		var video = getContentElements(root, id, binding, '_video');
		var showVideo = mediaKind === 'video';
		video.toggleClass('skyveContentHidden', ! showVideo);
		video.parent().toggleClass('skyveContentHidden', ! showVideo);
	};

	var getContentMarkupItems = function(root, id, binding) {
		var result = id ? root.$('.skyveContentMarkupAction-' + id + '_' + binding) : root.$();
		if (result.length > 0) {
			return result;
		}
		return root.$('.skyveContentMarkupAction-' + binding);
	};

	var setContentMarkupVisibility = function(root, id, binding, mediaKind) {
		getContentMarkupItems(root, id, binding).toggleClass('skyveContentHidden', mediaKind !== 'image');
	};
		
	var getContentWidget = function(id, binding, suffix) {
		var widget = id ? window.PF(id + '_' + binding + suffix) : null;
		return widget || window.PF(binding + suffix);
	};

	// The last PrimeFaces AJAX request sent, and the answers given so far in its gesture,
	// so that the request can be resent when the server asks a question.
	var lastRequest = null;

	// Remembers each PrimeFaces AJAX request as it is sent. Command buttons and p:ajax behaviours
	// both send through PrimeFaces.ajax.Request.send, which sends one queued request at a time.
	var recordRequests = function() {
		// Pages such as sign in load this script without PrimeFaces
		var request = window.PrimeFaces?.ajax?.Request;
		if (! request) {
			return;
		}
		var send = request.send;
		request.send = function(cfg) {
			// A resend carries the answers of its gesture; any other request starts a new gesture
			lastRequest = {cfg: cfg, answers: cfg.skyveAnswers || []};
			return send.apply(this, arguments);
		};
	};
	if (window.PrimeFaces?.ajax?.Request) {
		recordRequests();
	}
	else {
		document.addEventListener('DOMContentLoaded', recordRequests);
	}

	// Sends the last request again with the given answers in the _q request parameter.
	// The copy keeps the original's source, form, process, update and parameters, but not the state
	// PrimeFaces added when it handled the original (its promise, early post parameters and extension).
	var resendLastRequest = function(answers) {
		var cfg = $.extend({}, lastRequest.cfg);
		var ext = cfg.ext;
		delete cfg.ext;
		delete cfg.promise;
		delete cfg.earlyPostParams;
		cfg.params = $.grep(cfg.params || [], function(param) {
			return param.name !== '_q';
		});
		cfg.params.push({name: '_q', value: JSON.stringify(answers)});
		cfg.skyveAnswers = answers;
		PrimeFaces.ajax.Request.handle(cfg, ext);
	};

	// Shows a question as a modal dialog. Its title and buttons are set as text; its message is the server's sanitised
	// markup (DialogsProtocol.toJSON), shown as error messages are.
	// The default button has the focus, the focus stays within the dialog, and Escape and the close box
	// choose the button that aborts; if no button aborts, the user must choose one.
	var showQuestion = function(question, choose) {
		var previousFocus = document.activeElement;
		var zIndex = PrimeFaces.nextZindex();
		var mask = $('<div class="ui-widget-overlay ui-dialog-mask"></div>')
						.css({position: 'fixed', top: 0, left: 0, width: '100%', height: '100%', zIndex: zIndex});
		var titleId = 'skyveQuestionTitle';
		var messageId = 'skyveQuestionMessage';
		var dialog = $('<div class="ui-dialog ui-confirm-dialog ui-widget ui-widget-content ui-corner-all ui-shadow" role="alertdialog" aria-modal="true"></div>')
						.attr({'aria-labelledby': titleId, 'aria-describedby': messageId})
						.css({display: 'block', position: 'fixed', top: '50%', left: '50%', transform: 'translate(-50%, -50%)', zIndex: zIndex + 1, maxWidth: '90vw'});
		var titleBar = $('<div class="ui-dialog-titlebar ui-widget-header ui-helper-clearfix ui-corner-top"></div>').appendTo(dialog);
		$('<span class="ui-dialog-title"></span>').attr('id', titleId).text(question.title).appendTo(titleBar);
		$('<div class="ui-dialog-content ui-widget-content"></div>')
			.append($('<span class="ui-confirm-dialog-message"></span>').attr('id', messageId).css('white-space', 'pre-wrap').html(question.message))
			.appendTo(dialog);
		var buttonPane = $('<div class="ui-dialog-buttonpane ui-dialog-footer ui-widget-content ui-helper-clearfix"></div>').appendTo(dialog);

		var aborting = null;
		var defaultButton = null;
		var close = function(button) {
			$(document).off('focusin.skyveQuestion');
			dialog.remove();
			mask.remove();
			if (previousFocus?.focus) {
				previousFocus.focus();
			}
			choose(button);
		};
		$.each(question.buttons, function(index, button) {
			var element = $('<button type="button" class="ui-button ui-widget ui-state-default ui-corner-all ui-button-text-only"></button>')
							.append($('<span class="ui-button-text ui-c"></span>').text(button.label))
							.on('click', function() {
								close(button);
							})
							.appendTo(buttonPane);
			if (button.aborts) {
				aborting = button;
			}
			if (button.default) {
				defaultButton = element;
			}
		});
		if (aborting) {
			$('<a href="#" class="ui-dialog-titlebar-icon ui-dialog-titlebar-close ui-corner-all" role="button"></a>')
				.attr('aria-label', aborting.label)
				.append('<span class="ui-icon ui-icon-closethick"></span>')
				.on('click', function(event) {
					event.preventDefault();
					close(aborting);
				})
				.appendTo(titleBar);
		}

		dialog.on('keydown', function(event) {
			if ((event.key === 'Escape') && aborting) {
				event.preventDefault();
				close(aborting);
			}
			else if (event.key === 'Tab') {
				var focusable = dialog.find('button, a[href]');
				var first = focusable.first()[0];
				var last = focusable.last()[0];
				if (event.shiftKey && (document.activeElement === first)) {
					event.preventDefault();
					last.focus();
				}
				else if ((! event.shiftKey) && (document.activeElement === last)) {
					event.preventDefault();
					first.focus();
				}
			}
		});

		$(document.body).append(mask).append(dialog);
		var focusDefault = function() {
			(defaultButton || buttonPane.children().first()).trigger('focus');
		};
		// Keep the focus in the dialog, even when another component returns focus elsewhere as it closes
		$(document).on('focusin.skyveQuestion', function(event) {
			if (! $.contains(dialog[0], event.target)) {
				focusDefault();
			}
		});
		focusDefault();
	};

	// public
	return {
		getById: function(id) {
			return $(PrimeFaces.escapeClientId(id));
		},

		/**
		 * Shows a question the server asked while handling the last AJAX request, and acts on the user's answer.
		 * A button that does not abort adds its answer to the answers given so far in this gesture and resends
		 * the request with all of them in the _q parameter; a button that aborts ends the gesture.
		 *
		 * @param question	The question: its id, title, message and buttons, each with a code, label,
		 * 					whether it aborts and whether it is the default.
		 */
		ask: function(question) {
			var request = lastRequest;
			showQuestion(question, function(button) {
				if (! button.aborts) {
					lastRequest = request;
					resendLastRequest(request.answers.concat([{id: question.id, code: button.code}]));
				}
			});
		},

		morphFrom: function(source, target, options) {
			morphFrom(source, target, options);
		},

		morphWidgetFrom: function(source, widgetVar, options) {
			morphWidgetFrom(source, widgetVar, options);
		},

		lockPageScroll: function() {
			lockPageScroll();
		},

		unlockPageScroll: function() {
			unlockPageScroll();
		},
		
		getByIdEndsWith: function(id) {
			return $('[id$="' + id + '"]');
		},
		
		contentOverlayOnShow: function(id, url, lockScroll) {
			if (lockScroll) {
				lockPageScroll();
			}
			var binding = getUrlParameter(url, '_n');
			if (binding) {
				contentOverlayIdsByBinding[binding] = id;
			}
			delete actionUploadFrameIds[id + '_overlayiframe'];
			var iframe = SKYVE.PF.getById(id + '_overlayiframe');
			if (iframe.attr('src') !== url) {
				iframe.attr('src', url);
			}
		},
		
		contentOverlayOnHide: function(id, preserve, unlockScroll) {
			if (! preserve) {
				SKYVE.PF.getById(id + '_overlayiframe').attr('src','')
			}
			if (unlockScroll) {
				unlockPageScroll();
			}
		},
		
		afterContentUpload: function(binding, contentId, modoc, fileName, mediaKind, companionBinding) {
			var id = contentOverlayIdsByBinding[binding];
			setContentValue(window, id, binding, '_hidden', contentId);
			if (mediaKind && companionBinding) {
				setExactContentValue(window, id, companionBinding, '_hidden', mediaKind);
			}
			var url = 'content?_n=' + contentId + '&_doc=' + modoc + '&_b=' + unsanitiseBinding(binding);
			getContentElements(window, id, binding, '_link').off('click.skyveContentClear').attr('href', url).text('Content').attr('onclick', 'return true');
			setContentImageSrc(window, id, binding, url);
			setContentImagePlaceholder(window, id, binding, false);
			showContentVideo(window, id, binding, url);
			if (companionBinding) {
				setAutoContentVisibility(window, id, binding, mediaKind);
			}
			setContentMarkupVisibility(window, id, binding, mediaKind);
			var widget = getContentWidget(id, binding, 'Overlay');
			if (widget) {
				widget.hide();
			}
			SKYVE.PF.getById(id + '_overlayiframe').attr('src','');
			delete contentOverlayIdsByBinding[binding];
		},

		/**
		 * Notes that an upload page's upload action has run, so that hiding the page refreshes the view
		 * (see actionUploadRan), and closes the page of an upload that has succeeded, as afterContentUpload closes a
		 * content upload's: shows the page's messages in the view's growl, so that the user still sees them, then hides
		 * the overlay or dialog that holds the page's frame, whose hide handler then refreshes the view.
		 *
		 * @param uploadWindow	The upload page's window, in the frame.
		 * @param close	Whether to close the page: true when the upload succeeded, false when the page shows its problems.
		 * @param messages	When closing, the page's messages: each a severity, summary and detail, shown unescaped, as the
		 * 					page's growl shows them.
		 */
		afterActionUpload: function(uploadWindow, close, messages) {
			var frame = uploadWindow.frameElement;
			actionUploadFrameIds[frame.id] = true;
			if (close) {
				if (messages && (messages.length > 0)) {
					pushGrowls(messages);
				}
				var panel = $(frame).closest('.ui-overlaypanel, .ui-dialog');
				var widget = panel.length ? PrimeFaces.getWidgetById(panel.attr('id')) : null;
				if (widget) {
					widget.hide();
				}
			}
		},

		/**
		 * Indicates if the upload page in the overlay or dialog with this id has run its upload action since it was
		 * shown, and forgets it: its hide handler refreshes the view only then. A page closed without an upload has
		 * changed nothing, and a refresh sent when its hide ends could follow the request of the click that hid it, and
		 * re-render the view without that request's messages.
		 *
		 * @param id	The overlay's or dialog's id.
		 * @returns {boolean} true if the upload action has run.
		 */
		actionUploadRan: function(id) {
			var frameId = id + '_overlayiframe';
			var result = (actionUploadFrameIds[frameId] === true);
			delete actionUploadFrameIds[frameId];
			return result;
		},

		clearContentImage: function(binding, id, companionBinding) {
			setContentValue(window, id, binding, '_hidden', '');
			if (companionBinding) {
				setExactContentValue(window, id, companionBinding, '_hidden', '');
			}
			clearContentAnchor(window, id, binding);
			getContentElements(window, id, binding, '_image').attr('src','images/blank.gif');
			setContentImagePlaceholder(window, id, binding, true);
			showContentVideoPlaceholder(window, id, binding);
			if (companionBinding) {
				setAutoContentVisibility(window, id, binding, '');
			}
			setContentMarkupVisibility(window, id, binding, '');
		},
		
		clearContentLink: function(binding, id, companionBinding) {
			setContentValue(window, id, binding, '_hidden', '');
			if (companionBinding) {
				setExactContentValue(window, id, companionBinding, '_hidden', '');
			}
			clearContentAnchor(window, id, binding);
			showContentVideoPlaceholder(window, id, binding);
			if (companionBinding) {
				setAutoContentVisibility(window, id, binding, '');
			}
			setContentMarkupVisibility(window, id, binding, '');
		},

		clearContent: function(binding, id, companionBinding) {
			SKYVE.PF.clearContentLink(binding, id, companionBinding);
			getContentElements(window, id, binding, '_image').attr('src','images/blank.gif');
			setContentImagePlaceholder(window, id, binding, true);
		},

		contentMarkupOnShow: function(id, binding, url, companionBinding) {
			contentMarkupIdsByBinding[binding] = id;
			if (companionBinding) {
				contentMarkupCompanionIdsByBinding[binding] = companionBinding;
			}
			var finalUrl = url += '&_id=' + getContentElements(window, id, binding, '_hidden').val();
			SKYVE.PF.getById(id + '_markupiframe').attr('src', finalUrl);
		},

		contentMarkupOnHide: function(id) {
			SKYVE.PF.getById(id + '_markupiframe').attr('src','')
		},

		afterMarkupApply: function(binding, contentId, modoc, fileName) {
			var id = contentMarkupIdsByBinding[binding];
			setContentValue(window, id, binding, '_hidden', contentId);
			var companionBinding = contentMarkupCompanionIdsByBinding[binding];
			if (companionBinding) {
				setExactContentValue(window, id, companionBinding, '_hidden', 'image');
			}
			var url = 'content?_n=' + contentId + '&_doc=' + modoc + '&_b=' + unsanitiseBinding(binding);
			getContentElements(window, id, binding, '_link').off('click.skyveContentClear').attr('href', url).text('Content').attr('onclick', 'return true');
			setContentImageSrc(window, id, binding, url);
			setContentImagePlaceholder(window, id, binding, false);
			if (companionBinding) {
				setAutoContentVisibility(window, id, binding, 'image');
			}
			setContentMarkupVisibility(window, id, binding, 'image');
			var widget = getContentWidget(id, binding, 'Markup');
			if (widget) {
				widget.hide();
			}
			delete contentMarkupIdsByBinding[binding];
			delete contentMarkupCompanionIdsByBinding[binding];
		},

		tabChange: function(moduleName, documentName, id, index) {
			sessionStorage['tab_' + moduleName + '_' + documentName + '_' + id] = index;
			if (SKYVE.BizMap) {
				SKYVE.BizMap.resizeAll();
			}
			if (SKYVE.BizMapPicker) {
				SKYVE.BizMapPicker.resizeAll();
			}
		},
		
		getTextElement: function(id) {
			return SKYVE.PF.getById(id);
		},

		getTextValue: function(id) {
			return SKYVE.PF.getTextElement(id).val();
		},
		
		setTextValue: function(id, value) {
			SKYVE.PF.getTextElement(id).val(value);
		},

		getPasswordElement: function(id) {
			return SKYVE.PF.getById(id + 'password');
		},
		
		getPasswordValue: function(id) {
			return SKYVE.PF.getPasswordElement(id).val();
		},
		
		setPasswordValue: function(id, value) {
			SKYVE.PF.getPasswordElement(id).val(value);
		},

		// for selecting values and getting the selected value, use the PF SelectOneMenu API through widgetVar
		getComboElement: function(id) {
			return SKYVE.PF.getById(id);
		},

		// to perform a lookup, use the AutoComplete API through widgetVar
		getLookupElement: function(id) {
			return SKYVE.PF.getById(id);
		},
		
		getLookupValue: function(id) {
			return SKYVE.PF.getById(id + '_hinput').val();
		},
		
		setLookupValue: function(id, value) {
			SKYVE.PF.getById(id + '_hinput').val(value);
		},
		
		getLookupDescription: function(id) {
			return SKYVE.PF.getById(id + '_input').val();
		},
		
		setLookupDescription: function(id, value) {
			SKYVE.PF.getById(id + '_input').val(value);
		},
		
		getCheckboxElement: function(id) {
			return SKYVE.PF.getById(id);
		},
		
		getCheckboxValue: function(id) {
			var value = SKYVE.PF.getById(id + '_input').val();
			if (value == '0') {
				return null;
			}
			else if (value == '1') {
				return true;
			}
			else if (value == '2') {
				return false;
			}
			else {
				return SKYVE.PF.getById(id + '_input').is(":checked");
			}
		},
		
		setCheckboxValue: function(id, trueOrFalse) {
			SKYVE.PF.getById(id + '_input').prop('checked', trueOrFalse);

			var outerDiv = SKYVE.PF.getById(id);
			var innerDiv = outerDiv.find('.ui-chkbox-box');
			var innerSpan = innerDiv.find('.ui-chkbox-icon')
			if (trueOrFalse) {
				innerDiv.addClass('ui-state-active');
				innerSpan.addClass('ui-icon ui-icon-check')
			}
			else {
				innerDiv.removeClass('ui-state-active');
				innerSpan.removeClass('ui-icon ui-icon-check')
			}
		},

		// Called in the <head/> of PF pages when cold navigation to existing page.
		// ie Not from menu of conversation navigation
		establishHistory: function() {
			var sessionHistory = getSessionHistory();
			if (sessionHistory.length == 0) {
				var url = window.location.href;
				if (url.match(/.*[\?|\&]a\=e.*/) ||
						url.match(/.*[\?|\&]a\=e\&.*/)) {
					var referrer = document.referrer;
					if ((! referrer) || (referrer == '') || (referrer == url)) {
						referrer = SKYVE.Util.CONTEXT_URL;
					}
					sessionHistory.push(referrer);
					sessionStorage.sessionHistory = JSON.stringify(sessionHistory);
				}
			}
			//console.log('establish history ' + sessionStorage.sessionHistory);
		},
		
		// Called from the menu links to reset the history.
		startHistory: function(url) {
			sessionStorage.sessionHistory = '[]';
			window.location.assign(url);
			//console.log('start history ' + sessionStorage.sessionHistory);
		},
		
		// Called from New/Zoom In actions on DataGrids/ListGrids
		pushHistory: function(url) { // url is optional and browser wont change location if not defined
			var sessionHistory = getSessionHistory();
			sessionHistory.push(window.location.href);
			sessionStorage.sessionHistory = JSON.stringify(sessionHistory);
			if (url) {
				window.location.assign(url);
			}
			//console.log('push history ' + sessionStorage.sessionHistory);
		},
		
		// Called from OK, Delete and Cancel buttons on top-level edit views and
		// Zoom Out button on zoomed-in edit views.
		popHistory: function(redirect) {
			var sessionHistory = getSessionHistory();
			if (sessionHistory.length > 0) {
				var url = sessionHistory.pop();
				sessionStorage.sessionHistory = JSON.stringify(sessionHistory);
				if (redirect) {
					window.location.assign(url);
				}
			}
			//console.log('pop history ' + sessionStorage.sessionHistory);
		},
		
		// Called from Save button and from action buttons
		// when a bean was not persistent and becomes persistent from the button push.
		// It replaces the "new" URL (no i param) with an "edit" URL through the history stack.
		saveHistory: function(bizModule, bizDocument, bizId) {
			var sessionHistory = getSessionHistory();
			var historyChanged = false;
			for (var i = 0; i < sessionHistory.length; i++) {
				var url = sessionHistory[i];
				
				// NB can't just use indexOf() here - the entire URL parameter must match
				var tokens = url.split(/\?|\&/);
				var moduleParameterToken = 'm=' + bizModule;
				var documentParameterToken = 'd=' + bizDocument;
				var actionParameterFound = false;
				var moduleParameterFound = false;
				var documentParameterFound = false;
				var bizIdParameterFound = false;
				for (var j = 0; j < tokens.length; j++) {
					var token = tokens[j];
					if (token == 'a=e') {
						actionParameterFound = true;
					}
					else if (token == moduleParameterToken) {
						moduleParameterFound = true;
					}
					else if (token == documentParameterToken) {
						documentParameterFound = true;
					}
					else if (token.startsWith('i=')) {
						bizIdParameterFound = true;
					}
				}
				if (actionParameterFound && 
						moduleParameterFound && 
						documentParameterFound &&
						bizIdParameterFound) {
					url += '&i=' + bizId;
					sessionHistory[i] = url;
					historyChanged = true;
				}
			}
			if (historyChanged) {
				sessionStorage.sessionHistory = JSON.stringify(sessionHistory);
			}
			
			if (window.history) {
				if (history.replaceState) {
					var url = window.location.href + '&i=' + bizId;
					history.replaceState({}, '', url);
				}
			}
			//console.log('save history ' + sessionStorage.sessionHistory);
		},
		
        toggleFilters: function(dataTableId) {
            var hiddenClass = 'hiddenFilter';
            // test for element that ends with the dataTableId as it may be in a naming container
            var dataTable = $('[id$="' + dataTableId + '"]');
			if (dataTable != null) {
				var toggleClass = function() {
                    var filter = $(this);
                    if (filter.hasClass(hiddenClass)) {
                        filter.removeClass(hiddenClass);
                    } else {
                        filter.addClass(hiddenClass);
                    }
				};
				dataTable.find('.ui-filter-column').each(toggleClass);
				dataTable.find('.ui-column-customfilter').each(toggleClass);
				dispatchWindowScroll();
			}
		},
		
		onPushMessage: function(pushMessage) {
			var growls = [];

			for (var i = 0, l = pushMessage.length; i < l; i++) {
				var m = pushMessage[i];
				if (m.type == 'g') {
					growls.push({severity: m.severity, summary: m.message});
				}
				else if (m.type == 'm') {
					PrimeFaces.showMessageInDialog({severity: m.severity, summary: '', detail: m.message,escape: false});
				}
				else if (m.type == 'r') {
					pushRerender();
				}
				else if (m.type == 'j') {
					window[m.method](m.argument);
				}
				else if ((m.type == 'c') && document.getElementById('skyveCockpitHost')) {
					// a cockpit item says only what changed, for the cockpit to fetch, on a page that has the cockpit
					// (its host, from the cockpit:panel composite, which only a user who can use the cockpit gets)
					SKYVE.cockpit.changed(m);
				}
			}
			
			if (growls.length > 0) {
				pushGrowls(growls);
			}
		},
		
		gmap: function(options) {
			if (loadingMap) {
				setTimeout(function() {SKYVE.PF.gmap(options)}, 100);
			}
			else if (window.google && window.google.maps && window.SKYVE.BizMapPicker) {
				if (options.queryName || options.modelName) {
					return SKYVE.BizMap.create(options);
				}
				return SKYVE.BizMapPicker.create(options);
			}
			else {
				loadingMap = true;

				SKYVE.Util.loadJS('wicket/wicket.js?v=' + SKYVE.Util.v, function() {
					SKYVE.Util.loadJS('wicket/wicket-gmap3.js?v=' + SKYVE.Util.v, function() {
						var url = 'https://maps.googleapis.com/maps/api/js?v=3&libraries=drawing';
						if (SKYVE.Util.googleMapsV3ApiKey) {
							url += '&key=' + SKYVE.Util.googleMapsV3ApiKey;
						}
						SKYVE.Util.loadJS(url, function() {
							SKYVE.Util.loadJS('skyve/prime/skyve-gmap-min.js?v=' + SKYVE.Util.v, function() {
								loadingMap = false;
								if (options.queryName || options.modelName) {
									return SKYVE.BizMap.create(options);
								}
								return SKYVE.BizMapPicker.create(options);
							});
						});
					});
				});
			}
		},
		
		leaflet: function(options) {
			if (loadingMap) {
				setTimeout(function() {SKYVE.PF.leaflet(options)}, 100);
			}
			else if (window.L && window.SKYVE.BizMapPicker) {
				if (options.queryName || options.modelName) {
					return SKYVE.BizMap.create(options);
				}
				return SKYVE.BizMapPicker.create(options);
			}
			else {
				loadingMap = true;

				SKYVE.Util.loadCSS('leaflet/leaflet.css?v=' + SKYVE.Util.v, function() {
					SKYVE.Util.loadJS('leaflet/leaflet.js?v=' + SKYVE.Util.v, function() {
						SKYVE.Util.loadJS('leaflet/Path.Drag.js?v=' + SKYVE.Util.v, function() {
							SKYVE.Util.loadJS('leaflet/Leaflet.Editable.js?v=' + SKYVE.Util.v, function() {
								SKYVE.Util.loadCSS('leaflet/MarkerCluster.css?v=' + SKYVE.Util.v, function() {
									SKYVE.Util.loadCSS('leaflet/MarkerCluster.Default.css?v=' + SKYVE.Util.v, function() {
										SKYVE.Util.loadJS('leaflet/leaflet.markercluster.js?v=' + SKYVE.Util.v, function() {
											SKYVE.Util.loadCSS('leaflet/leaflet.fullscreen.css?v=' + SKYVE.Util.v, function() {
												SKYVE.Util.loadJS('leaflet/Leaflet.fullscreen.min.js?v=' + SKYVE.Util.v, function() {
													SKYVE.Util.loadJS('skyve/prime/skyve-leaflet-min.js?v=' + SKYVE.Util.v, function() {
														loadingMap = false;
														if (options.queryName || options.modelName) {
															return SKYVE.BizMap.create(options);
														}
														return SKYVE.BizMapPicker.create(options);
													});
												});
											});
										});
									});
								});
							});
						});
					});
				});
			}
		},

		// This is called by PF charts to lose the 2:1 aspect ratio.
		chartExtender: function() {		
			if (! this.cfg.config.options) {
				this.cfg.config.options = {};
			}
			this.cfg.config.options.responsive = true;
			this.cfg.config.options.maintainAspectRatio = false;
		},
					
		sidebar: function(widgetId, width, breakpoint, floatingWidth, viewSuffix) {
			$(function() {
				var	win = $(window);
				var head = $('head');
				var body = $('body');
				var sidebar = $('#'+widgetId);
				var sidebarInner = sidebar.children('.inner');

				if ($('#sidebarStyle' + viewSuffix).length == 0) { // DNE
					$('<style id="sidebarStyle' + viewSuffix + '">.sidebar' + viewSuffix + '{background-color:white;font-size:0.9em;position:relative;width:' + width + ';flex-grow:0;flex-shrink:0;transition:margin-right 0.5s ease,box-shadow 0.5s ease;}' +
						'.sidebar' + viewSuffix + ' .toggle{text-decoration:none;transition:right 0.5s ease;-webkit-tap-highlight-color:rgba(255,255,255,0);border:0;display:none;position:absolute;top:calc(50% - 3.75em);right:calc(' + floatingWidth + 'px - 3em);width:4em;height:7.5em;line-height:6.25em;text-align:center;z-index:10000;}' + 
						'.sidebar' + viewSuffix + ' .toggle:before{font-family:FontAwesome;font-size:1.1rem;font-style:normal;font-weight:normal;text-transform:none !important;content:\'>\';height:inherit;right:0;line-height:inherit;position:absolute;text-indent:0;top:0;width:inherit;color:#7f888f;margin-right:1.5em;margin-top:-0.5em;z-index:1;}' + 
						'.sidebar' + viewSuffix + ' .toggle:after{background:rgba(222,225,226,0.75);border-radius:0.375em;content:\'\';height:3em;right:2em;position:absolute;top:1em;width:3em;}' +
						'.sidebar' + viewSuffix + '.inactive{margin-right:-' + floatingWidth + 'px;}.sidebar' + viewSuffix + '.inactive .toggle:before{content:\'<\';}' +
						'@media screen and (max-width:' + breakpoint + 'px){' +
							'.sidebar' + viewSuffix + '{box-shadow:0 0 5em 0 rgba(0,0,0,0.175);position:fixed;top:0;right:0;width:' + floatingWidth + 'px;height:100%;z-index:10000;}' +
							// beside a docked cockpit (editorial: see skyve-cockpit-docked in main.css), and under it (its host is
							// z-index 23), so that when it is slid out (inactive) it goes behind the panel, not over it
							'body.skyve-cockpit-docked .sidebar' + viewSuffix + '{right:var(--skyve-cockpit-width);z-index:22;}' +
							'.sidebar' + viewSuffix + '.inactive{box-shadow:none;}' +
							'.sidebar' + viewSuffix + '>.inner{position:absolute;top:0;right:0;width:100%;height:100%;overflow-x:hidden;overflow-y:auto;-webkit-overflow-scrolling:touch;}' +
							'.sidebar' + viewSuffix + ' .toggle{display:flex;}' +
						'}</style>').appendTo(head);
				}
				win.on('resize', function() {
					if (win.width() <= breakpoint) {
						sidebar.addClass('inactive');
					}
					else {
						sidebar.removeClass('inactive');
					}
				});
				win.trigger('resize'); // initial setting
				
				// Toggle.
				$('<a href="#' + widgetId + '" class="toggle"></a>')
					.appendTo(sidebar)
					.on('click', function(event) {
						event.preventDefault();
						event.stopPropagation();
						sidebar.toggleClass('inactive');
					});
					
				// Show the hidden sidebar once the transition is mostly over
				window.setTimeout(function() {
					sidebar.show();
				}, 100);
			});
		}
	};
}();

// Reserve label space per visual form row. Hidden measurement labels stay floated so
// focusing an empty field does not change row height. No polling or per-keystroke work.
(function() {
	var rows = new Map();
	var dirtyRows = new Set();
	var frame = null;
	var observedSizes = new WeakMap();
	var owners = new WeakMap();
	var resizeObserver = new ResizeObserver(function(entries) {
		entries.forEach(function(entry) {
			var previous = observedSizes.get(entry.target);
			var width = entry.contentRect.width;
			// Padding can change row/cell height; only label height is an input.
			var height = entry.target.tagName === 'LABEL' ? entry.contentRect.height : 0;
			if (!previous || previous.width !== width || previous.height !== height) {
				observedSizes.set(entry.target, {width: width, height: height});
				schedule(owners.get(entry.target));
			}
		});
	});

	function schedule(row) {
		if (row) {
			dirtyRows.add(row);
		}
		if (frame === null && dirtyRows.size) {
			frame = requestAnimationFrame(updateRows);
		}
	}

	function updateRows() {
		frame = null;
		var changes = [];
		// Complete all geometry reads before writing any padding.
		dirtyRows.forEach(function(row) {
			var state = rows.get(row);
			if (!state || !row.isConnected || !row.getClientRects().length) {
				return;
			}
			var lines = new Map();
			state.cells.forEach(function(originalPadding, cell) {
				if (!cell.getClientRects().length) {
					return;
				}
				var top = cell.offsetTop;
				var line = lines.get(top);
				if (!line) {
					line = {height: 0, cells: []};
					lines.set(top, line);
				}
				line.cells.push({cell: cell, padding: originalPadding});
			});
			state.fields.forEach(function(field) {
				if (field.label.getClientRects().length) {
					var line = lines.get(field.cell.offsetTop);
					if (line) {
						line.height = Math.max(line.height, 16, Math.ceil(field.measure.getBoundingClientRect().height + 4));
					}
				}
			});
			lines.forEach(function(line) {
				line.cells.forEach(function(item) {
					changes.push({cell: item.cell, padding: line.height ? line.height + 'px' : item.padding});
				});
			});
		});
		dirtyRows.clear();
		changes.forEach(function(change) {
			if (change.cell.style.paddingTop !== change.padding) {
				change.cell.style.paddingTop = change.padding;
			}
		});
	}

	function removeField(field) {
		resizeObserver.unobserve(field.measure);
		field.mirror.remove();
	}

	function registerRow(row, records) {
		var state = rows.get(row);
		if (!state) {
			state = {cells: new Map(), fields: new Map(), observer: new MutationObserver(function(mutations) {
				// Rebuild a removed mirror or measurement label; ignore other mirror changes.
				var changes = mutations.filter(function(mutation) {
					var target = mutation.target.nodeType === 1 ? mutation.target : mutation.target.parentElement;
					if (target && mutation.type === 'childList' && Array.from(mutation.removedNodes).some(function(node) {
						return node.nodeType === 1 && (node.classList.contains('skyve-floating-label-measure') ||
							(target.classList.contains('skyve-floating-label-measure') && node.tagName === 'LABEL'));
					})) {
						return true;
					}
					if (!target || target.closest('.skyve-floating-label-measure')) {
						return false;
					}
					if (mutation.type === 'attributes' || target.closest('.skyve-floating-label > label')) {
						return true;
					}
					// Ignore editing inside controls; only field/cell structure affects registration.
					return mutation.type === 'childList' && Array.from(mutation.addedNodes).concat(Array.from(mutation.removedNodes)).some(function(node) {
						return node.nodeType === 1 && !node.classList.contains('skyve-floating-label-measure') &&
							(target === row || node.matches('.field, .skyve-floating-label, label') || node.querySelector('.field > .skyve-floating-label'));
					});
				});
				if (changes.length) {
					// Class/style changes usually only need geometry recalculation.
					if (changes.some(function(change) {
						return change.type !== 'attributes' || change.target.closest('label') ||
							state.fields.has(change.target) || change.target.matches('.field, .skyve-floating-label');
					})) {
						registerRow(row, changes);
					}
					schedule(row);
				}
			})};
			rows.set(row, state);
			owners.set(row, row);
			resizeObserver.observe(row);
			state.observer.observe(row, {childList: true, characterData: true, subtree: true,
				attributes: true, attributeFilter: ['class', 'style', 'hidden']});
		}
		var fields = new Set();
		var changed = false;
		state.cells.forEach(function(padding, cell) {
			if (cell.parentElement !== row) {
				resizeObserver.unobserve(cell);
				cell.style.paddingTop = padding;
				state.cells.delete(cell);
				changed = true;
			}
		});
		Array.from(row.children).forEach(function(cell) {
			if (!state.cells.has(cell)) {
				state.cells.set(cell, cell.style.paddingTop);
				owners.set(cell, row);
				resizeObserver.observe(cell);
				changed = true;
			}
			cell.querySelectorAll('.field > .skyve-floating-label').forEach(function(span) {
				if (span.closest('.skyve-form-row') !== row) {
					return;
				}
				var label = span.querySelector(':scope > label');
				if (!label) {
					return;
				}
				fields.add(span);
				var field = state.fields.get(span);
				if (field && field.label === label && field.cell === cell &&
					field.mirror.parentElement === span && field.measure.parentElement === field.mirror &&
					!(records || []).some(function(record) { return label.contains(record.target); })) {
					return;
				}
				if (field) {
					removeField(field);
				}
				var mirror = document.createElement('span');
				mirror.className = 'ui-float-label skyve-floating-label skyve-floating-label-measure';
				mirror.setAttribute('aria-hidden', 'true');
				mirror.inert = true;
				var filled = document.createElement('span');
				filled.className = 'ui-inputwrapper-filled';
				mirror.appendChild(filled);
				var measure = label.cloneNode(true);
				measure.removeAttribute('id');
				measure.removeAttribute('for');
				measure.querySelectorAll('[id]').forEach(function(element) {
					element.removeAttribute('id');
				});
				mirror.appendChild(measure);
				span.appendChild(mirror);
				state.fields.set(span, {cell: cell, label: label, mirror: mirror, measure: measure});
				owners.set(measure, row);
				resizeObserver.observe(measure);
				changed = true;
			});
		});
		state.fields.forEach(function(field, span) {
			if (!fields.has(span)) {
				removeField(field);
				state.fields.delete(span);
				changed = true;
			}
		});
		if (changed) {
			schedule(row);
		}
	}

	function cleanupDetachedRows() {
		rows.forEach(function(state, row) {
			if (!row.isConnected) {
				state.observer.disconnect();
				resizeObserver.unobserve(row);
				state.cells.forEach(function(padding, cell) {
					resizeObserver.unobserve(cell);
					cell.style.paddingTop = padding;
				});
				state.fields.forEach(removeField);
				rows.delete(row);
				dirtyRows.delete(row);
			}
		});
	}

	function registerRows() {
		cleanupDetachedRows();
		document.querySelectorAll('.skyve-form-row').forEach(function(row) {
			// Side-label-only rows need no observers or measurements.
			if (rows.has(row) || row.querySelector('.field > .skyve-floating-label')) {
				registerRow(row);
			}
		});
	}

	function start() {
		registerRows();
		$(document).on('pfAjaxComplete', registerRows);
		new MutationObserver(function(mutations) {
			if (mutations.some(function(mutation) {
				return Array.from(mutation.removedNodes).some(function(node) {
					return node.nodeType === 1 && (rows.has(node) || node.querySelector('.skyve-form-row'));
				});
			})) {
				cleanupDetachedRows();
			}
		}).observe(document.documentElement, {childList: true, subtree: true});
	}
	if (document.readyState === 'loading') {
		document.addEventListener('DOMContentLoaded', start);
	}
	else {
		start();
	}
})();

// Keep Skyve DataGrids as tables while their columns and rendered content fit.
// Observe the containing column rather than the table: switching to cards changes table width.
(function() {
	var observers = new Map();

	function updateCardLayout(grid, state) {
		var width = state.container.getBoundingClientRect().width;
		if (width <= 0 || width === state.lastWidth) {
			return;
		}
		state.lastWidth = width;
		var columnWidth = parseFloat(getComputedStyle(grid).getPropertyValue('--skyve-card-breakpoint')) || 0;

		if (grid.classList.contains('skyve-card-grid-active')) {
			if (width < Math.max(columnWidth, state.minimumTableWidth)) {
				return;
			}
			grid.classList.remove('skyve-card-grid-active');
		}

		var wrapper = grid.querySelector('.ui-datatable-tablewrapper');
		if (wrapper && wrapper.clientWidth > 0) {
			var overflow = wrapper.scrollWidth > wrapper.clientWidth + 1;
			if (width < columnWidth || overflow) {
				// Cell controls may wrap before the table itself overflows.
				state.minimumTableWidth = overflow ? Math.max(width + 1, wrapper.scrollWidth) : 0;
				grid.classList.add('skyve-card-grid-active');
			}
			else {
				state.minimumTableWidth = 0;
			}
		}
		else {
			// A hidden tab has no measurable table; retry when it becomes visible.
			state.lastWidth = null;
		}
	}

	function registerCardGrids(refresh) {
		observers.forEach(function(state, grid) {
			if (!document.contains(grid) || grid.parentElement !== state.container) {
				state.observer.disconnect();
				observers.delete(grid);
			}
		});
		document.querySelectorAll('.skyve-card-grid').forEach(function(grid) {
			if (!grid.parentElement) {
				return;
			}
			var state = observers.get(grid);
			if (state) {
				if (refresh) {
					// Ajax can change columns or row content without replacing the grid.
					grid.classList.remove('skyve-card-grid-active');
					state.minimumTableWidth = 0;
					state.lastWidth = null;
					updateCardLayout(grid, state);
				}
				return;
			}
			state = {container: grid.parentElement, minimumTableWidth: 0, lastWidth: null};
			var observer = new ResizeObserver(function() {
				updateCardLayout(grid, state);
			});
			state.observer = observer;
			observer.observe(state.container);
			observers.set(grid, state);
			updateCardLayout(grid, state);
		});
	}

	function startCardGrids() {
		registerCardGrids(false);
		$(document).on('pfAjaxComplete', function() {
			registerCardGrids(true);
		});
	}
	if (document.readyState === 'loading') {
		document.addEventListener('DOMContentLoaded', startCardGrids);
	}
	else {
		startCardGrids();
	}
})();
