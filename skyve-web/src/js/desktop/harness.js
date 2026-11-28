isc.BizUtil.addClassProperties({
	headerTemplate: null,
	userContactImageUrl: null,

	/**
	 * Initializes the layout and components for the application.
	 * @param {string} logoSrc - source URL for the logo image.
	 * @param {Array} menuConfig - configuration for the menu items.
	 * @param {Array} dataSourceConfig - configuration for the data sources.
	 */
	init: function (logoSrc, menuConfig, dataSourceConfig) {
		// An application's home.xhtml from before the cockpit neither loads it nor writes its mount options, so the
		// cockpit is off there whatever the user's roles: no button, no panel, no pushes or context passed to it.
		if (!isc.BizUtil.cockpitMount) {
			isc.BizUtil.canUseCockpit = false;
		}
		this.createBodyLayout(logoSrc);
		this.createMenuSections(menuConfig);
		this.createDataSources(dataSourceConfig);
		this.addListViewToDetails();

		this.createTextSearchComponents();
	},

	/**
	 * Creates the main body layout: the left-hand menu, the right-hand details panel and, when the user can use the
	 * cockpit, its column on the right (see createCockpitPanel), which mounts the panel as it is drawn.
	 * @param {string} logoSrc - source URL for the logo image.
	 */
	createBodyLayout: function (logoSrc) {
		const members = [this.createLeftMenuPanel(logoSrc), this.createRightDetailsPanel()];
		if (isc.BizUtil.canUseCockpit) {
			members.push(this.createCockpitPanel());
		}
		isc.HLayout.create({
			ID: "body",
			autoDraw: true,
			width: "100%",
			height: "100%",
			backgroundColor: "whitesmoke",
			padding: 10,
			members,
		});
	},

	/**
	 * Creates the column on the right of the body that holds the cockpit's panel (skyve/vue/cockpit.js), as wide as
	 * the panel while it is open and docked, and otherwise 1 pixel (below 960 pixels the panel is a full-screen
	 * sheet, fixed, inside it). The panel is mounted when the column is drawn, and mounted again if it is ever redrawn,
	 * as a redraw replaces the column's content; both are hooked, as SmartClient's draw does not call redraw. It opens the records and lists the cockpit links to in place.
	 * @returns {isc.Canvas} the column.
	 */
	createCockpitPanel: function () {
		const mount = () => SKYVE.cockpit.mount(document.getElementById("skyveCockpitHost"), {
			...isc.BizUtil.cockpitMount,
			renderer: "sc",
		});
		const panel = isc.Canvas.create({
			width: 1,
			height: "100%",
			overflow: "hidden",
			redrawOnResize: false,
			contents: '<div id="skyveCockpitHost" style="height:100%"></div>',
			draw() {
				this.Super("draw", arguments);
				mount();
				return this;
			},
			redraw() {
				this.Super("redraw", arguments);
				mount();
				return this;
			},
		});
		window.addEventListener("skyve-cockpit-layout", (event) => {
			panel.setWidth(event.detail.docked ? event.detail.width : 1);
		});
		window.addEventListener("skyve-cockpit-open-record", (event) => {
			if (this.openCockpitRecord(event.detail)) {
				event.preventDefault();
			}
		});
		window.addEventListener("skyve-cockpit-open-list", (event) => {
			if (this.openCockpitList(event.detail)) {
				event.preventDefault();
			}
		});
		return panel;
	},

	/**
	 * Whether a module named in a cockpit link is one the menu or a loaded view knows.
	 * @param {*} module - the module name, not trusted.
	 * @returns {boolean} whether it is known.
	 */
	isCockpitModule: function (module) {
		return typeof module === "string" &&
			(Object.hasOwn(isc.BizUtil._modules, module) || isc.Canvas.getById(`${module}Tree`)?.data?.root?.name === module);
	},

	/**
	 * Whether a document or query name in a cockpit link is a plain name that is not an Object property.
	 * @param {*} name - the name, not trusted.
	 * @returns {boolean} whether it is plain.
	 */
	isPlainCockpitName: function (name) {
		return typeof name === "string" && /^[A-Za-z_]\w*$/.test(name) && !(name in Object.prototype);
	},

	/**
	 * Opens a record that the cockpit links to, in place of the harness's view, as the menu opens an edit view. The
	 * link is not trusted: unless its module is one the menu or a loaded view knows and its document is a plain name
	 * that is not an Object property, it is left to the cockpit, which goes to the router URL. The server checks access
	 * to the view and the record as for any other edit, and the current view is hidden only once the view has come.
	 * @param {Object} link - {module, document, bizId}.
	 * @returns {boolean} whether the record is being opened here.
	 */
	openCockpitRecord: function (link) {
		const { module, document: documentName, bizId } = link || {};
		if (!this.isCockpitModule(module) || !this.isPlainCockpitName(documentName) || typeof bizId !== "string" || !bizId) {
			return false;
		}
		// the current view stays until the server has given the document's view: a failed one (no such document, or
		// one the user may not open) answers with a warning and calls nothing back
		isc.BizUtil.getEditView(module, documentName, (view) => {
			const details = isc.Canvas.getById("details");
			this.hideCurrentView(details);
			details.addMember(view);
			isc.BizUtil._currentView = view;
			view.editInstance(bizId);
		});
		return true;
	},

	/**
	 * Opens a list that the cockpit links to (a document's or a metadata query's), in place of the harness's view, as
	 * the menu opens a list: in the grid, with the data source the menu or the home list defined for it. A query's list
	 * is the data source of its name; a document's is the data source of its name (the module's query of that name, or
	 * the document's generated default query) or else the one its menu item uses (see cockpitMenuList). The link is not
	 * trusted: unless its module is one the menu or a loaded view knows, its name is a plain name that is not an Object
	 * property, and the desktop has a data source for it, it is left to the cockpit, which goes to the router URL (a
	 * page load, where the server defines the list). The server checks access to the list's rows as for any other list.
	 * @param {Object} link - {module, document, query}: the list of a document, or of a query (the other null).
	 * @returns {boolean} whether the list is being opened here.
	 */
	openCockpitList: function (link) {
		const { module, document: documentName, query } = link || {};
		const name = query ?? documentName;
		if (!this.isCockpitModule(module) || !this.isPlainCockpitName(name)) {
			return false;
		}
		const dataSourceName = `${module}_${name}`;
		if (isc.isA.DataSource(isc.ListView._getDataSource(dataSourceName))) {
			this.showListView(isc.Canvas.getById("details"));
			isc.ListView.setGridDataSource(dataSourceName);
			return true;
		}
		const item = query ? null : this.cockpitMenuList(module, documentName);
		if (!item) {
			return false;
		}
		this.showListView(isc.Canvas.getById("details"));
		isc.ListView.setGridDataSource(`${module}_${item.name}`, item.config);
		return true;
	},

	/**
	 * Finds the menu item that lists a document's rows in its module's menu: a document's list in the menu is a grid of
	 * the document's default query, whose data source (module_query) has the document as its modoc. Only the server
	 * knows which query is the default, so this is the one grid item whose data source lists the document's rows and
	 * is neither a summary (aggregate) nor a model's list, which may be a filtered query of the document rather than its
	 * default query. The same query listed in more than one group counts once (its first item is opened); with none, or
	 * more than one query, the list is left to the router.
	 * @param {string} module - a module the desktop knows.
	 * @param {string} documentName - a plain document name.
	 * @returns {Object|null} the menu item ({name, config}), or null.
	 */
	cockpitMenuList: function (module, documentName) {
		const modoc = `${module}.${documentName}`;
		const nodes = isc.Canvas.getById(`${module}Tree`)?.data?.getAllNodes() ?? [];
		const lists = nodes.filter((node) => {
			if ((node.ref !== "grid") || (typeof node.name !== "string") || node.name.includes("__")) {
				return false;
			}
			const dataSource = isc.ListView._getDataSource(`${module}_${node.name}`);
			return isc.isA.DataSource(dataSource) && (dataSource.modoc === modoc) && !dataSource.aggregate;
		});
		return (new Set(lists.map((node) => node.name)).size === 1) ? lists[0] : null;
	},

	/**
	 * Shows the list view in the details panel, hiding the current view, unless the list view is the current view.
	 * @param {isc.VLayout} details - the details panel.
	 */
	showListView: function (details) {
		if (isc.BizUtil._currentView !== isc.ListView.contents) {
			this.hideCurrentView(details);
			isc.BizUtil._currentView = isc.ListView.contents;
			details.showMember(isc.ListView.contents);
		}
	},

	/**
	 * Hides the harness's current view: the list view, or an edit view, which is given back to its pool.
	 * @param {isc.VLayout} details - the details panel.
	 */
	hideCurrentView: function (details) {
		const view = isc.BizUtil._currentView;
		if (view === isc.ListView.contents) {
			details.hideMember(view);
		} else if (view) {
			if (details.hasMember(view)) {
				details.hideMember(view);
			}
			isc.BizUtil.relinquishEditView(view);
		}
	},

	/**
	 * Creates the left-hand menu panel with logo and accordion menu.
	 * @param {string} logoSrc - source URL for the logo image.
	 * @returns {isc.VLayout} the left-hand menu panel.
	 */
	createLeftMenuPanel: function (logoSrc) {
		return isc.VLayout.create({
			ID: "lhsmenu",
			width: "30%",
			showResizeBar: true,
			backgroundColor: "white",
			border: "1px solid #c0c0c0",
			showShadow: true,
			shadowSoftness: 10,
			shadowOffset: 0,
			members: [this.createLeftMenuContents(logoSrc)],
		});
	},

	/**
	 * Creates the framed contents of the left-hand menu panel.
	 * @param {string} logoSrc - source URL for the logo image.
	 * @returns {isc.VLayout} the framed logo and accordion menu.
	 */
	createLeftMenuContents: function (logoSrc) {
		return isc.VLayout.create({
			ID: "lhsmenuContents",
			width: "100%",
			height: "100%",
			backgroundImage: "background.png",
			backgroundRepeat: "repeat",
			overflow: "hidden",
			membersMargin: 2,
			layoutMargin: 2,
			margin: 2,
			members: [
				isc.Img.create({
					height: isc.BizUtil.BRAND_BAR_HEIGHT,
					backgroundColor: isc.BizUtil.BRAND_BAR_BACKGROUND_COLOR,
					imageType: "stretch",
					src: logoSrc,
					overflow: "clip-h",
					styleName: "logo",
					showDisabled: false,
					showDown: false,
					showFocus: false,
					showFocused: false,
					showFocusedAsOver: false,
					showRollOver: false,
				}),
				isc.SectionStack.create({
					ID: "adminStack",
					width: "100%",
					visibilityMode: "mutex",
					animateSections: false,
					overflow: "hidden",
					headerHeight: 30,
				}),
			],
		});
	},

	/**
	 * Creates the right-hand details panel.
	 * @returns {isc.VLayout} the right-hand details panel.
	 */
	createRightDetailsPanel: function () {
		return isc.VLayout.create({
			ID: "details",
			width: "100%",
			height: "100%",
			backgroundColor: "whitesmoke",
			border: "1px solid #c0c0c0",
			showShadow: true,
			shadowSoftness: 10,
			shadowOffset: 0,
		});
	},

	/**
	 * Creates menu sections based on the provided menu configuration.
	 * @param {Array} menuConfig - configuration for the menu items.
	 */
	createMenuSections: function (menuConfig) {
		const adminStack = isc.Canvas.getById("adminStack");

		menuConfig.forEach((item) => {
			const menu = this.createMenuTreeGrid(item);
			adminStack.addSection({
				title: item.title,
				expanded: item.open,
				items: [menu],
			});
			menu.getData().openAll();
		});
	},

	/**
	 * Creates a TreeGrid for a menu item.
	 * @param {Object} item - configuration for the menu item.
	 * @returns {isc.TreeGrid} the created TreeGrid.
	 */
	createMenuTreeGrid: function (item) {
		return isc.TreeGrid.create({
			ID: `${item.name}Tree`,
			showHeader: false,
			showOpenIcons: false,
			showDropIcons: false,
			showConnectors: true,
			showRollOver: false,
			leaveScrollbarGap: false,
			nodeIcon: null,
			folderIcon: null,
			closedIconSuffix: "",
			canDragRecordsOut: true,
			dragDataAction: "copy",
			data: isc.Tree.create({
				modelType: "children",
				nameProperty: "desc",
				childrenProperty: "sub",
				root: item.root,
			}),
			leafClick: (viewer, leaf, recordNum) =>
				this.handleMenuItemClick(viewer, leaf, recordNum),
		});
	},

	/**
	 * Handles click events on menu items.
	 * The SAIL recorder (src/js/sail/recorder-sc.js) wraps this method to record navigateMenu: keep its arguments.
	 * @param {isc.TreeGrid} viewer - the TreeGrid that triggered the event.
	 * @param {Object} leaf - the clicked leaf node.
	 * @param {number} recordNum - the record number of the clicked leaf.
	 */
	handleMenuItemClick: function (viewer, leaf, recordNum) {
		const details = isc.Canvas.getById("details");
		if (leaf.ref === "link") {
			window.location = leaf.name;
		} else if (leaf.ref === "edit") {
			this.handleEditView(leaf, viewer, details);
		} else {
			this.handleListView(leaf, viewer, details);
		}
	},

	/**
	 * Handles the display of edit views.
	 * @param {Object} leaf - the clicked leaf node.
	 * @param {isc.TreeGrid} viewer - the TreeGrid that triggered the event.
	 * @param {isc.VLayout} details - the details panel.
	 */
	handleEditView: function (leaf, viewer, details) {
		this.hideCurrentView(details);

		isc.BizUtil.getEditView(
			leaf.module ? leaf.module : viewer.data.root.name,
			leaf.name,
			(view) => {
				details.addMember(view);
				isc.BizUtil._currentView = view;
				view.newInstance();
			},
		);
	},

	/**
	 * Handles the display of list views.
	 * @param {Object} leaf - the clicked leaf node.
	 * @param {isc.TreeGrid} viewer - the TreeGrid that triggered the event.
	 * @param {isc.VLayout} details - the details panel.
	 */
	handleListView: function (leaf, viewer, details) {
		this.showListView(details);

		const dataSourceName = `${viewer.data.root.name}_${leaf.name}`;
		switch (leaf.ref) {
			case "grid":
				isc.ListView.setGridDataSource(dataSourceName, leaf.config);
				break;
			case "cal":
				isc.ListView.setCalendarDataSource(dataSourceName, leaf.config);
				break;
			case "tree":
				isc.ListView.setTreeDataSource(dataSourceName, leaf.config);
				break;
			case "map":
				isc.ListView.setMapDataSource(dataSourceName, leaf.config);
				break;
			default:
				alert(`Menu ref of ${leaf.ref} is unknown`);
		}
	},

	/**
	 * Creates data sources based on the provided configuration.
	 * @param {Array} dataSourceConfig - configuration for the data sources.
	 */
	createDataSources: function (dataSourceConfig) {
		dataSourceConfig.forEach((item) => {
			item.fields.add({ name: "operator", type: "text", hidden: true });
			item.fields.add({ name: "criteria", type: "text", hidden: true });
			item.fields.add({ name: "bizId", primaryKey: true, hidden: true });
			item.fields.add({ name: "bizLock", hidden: true });
			item.fields.addAt(
				{
					name: "bizTagged",
					title: "Tag",
					type: "boolean",
					validOperators: ["equals"],
				},
				0,
			);
			item.fields.addAt(
				{
					name: "bizFlagComment",
					title: "Flag",
					canFilter: SKYVE.Util.canFlag,
				},
				1,
			);

			isc.RestDataSource.create({
				ID: item.ID,
				dataFormat: "json",
				jsonPrefix: "",
				jsonSuffix: "",
				dataURL: "smartlist",
				operationBindings: [
					{ operationType: "fetch", dataProtocol: "postParams" },
					{ operationType: "update", dataProtocol: "postParams" },
					{ operationType: "add", dataProtocol: "postParams" },
					{ operationType: "remove", dataProtocol: "postParams" },
				],
				criteriaPolicy: "dropOnChange",
				title: item.title,
				modoc: item.modoc,
				icon: item.icon,
				fontIcon: item.fontIcon,
				aggregate: item.aggregate,
				canCreate: item.canCreate,
				canUpdate: item.canUpdate,
				canDelete: item.canDelete,
				cellHeight: item.cellHeight,
				fields: item.fields,
			});
		});
	},

	/**
	 * Adds the list view to the details panel.
	 */
	addListViewToDetails: function () {
		const details = isc.Canvas.getById("details");
		isc.BizUtil._currentView = isc.ListView.contents;
		details.addMember(isc.ListView.contents);
		details.hideMember(isc.ListView.contents);
	},

	/**
	 * Creates and initializes the text search components.
	 */
	createTextSearchComponents: function () {
		isc.RestDataSource.create({
			ID: "textSearch",
			dataFormat: "json",
			dataURL: "smartsearch",
			criteriaPolicy: "dropOnChange",
			fields: [
				{ name: "icon", title: "Icon" },
				{ name: "doc", title: "Document" },
				{ name: "bizKey", title: "Description" },
				{ name: "excerpt", title: "Excerpt" },
				{ name: "score", title: "Score (%)", type: "integer" },
				{ name: "data", type: "link", title: "Data", target: "_self" },
				{ name: "content", type: "link", title: "Content", target: "_blank" },
			],
		});

		isc.DynamicForm.create({
			ID: "textSearchForm",
			margin: 2,
			width: 550,
			height: 40,
			numCols: 3,
			colWidths: [250, "*", 100],
			items: [
				{
					name: "query",
					title: "Type and press search or enter",
					type: "text",
					keyPress: function (item, form, keyName) {
						if (keyName === "Enter" && form.validate(false)) {
							item.form.doSearch();
						}
					},
					required: true,
					validators: [
						{
							clientOnly: true,
							type: "lengthRange",
							min: 4,
							errorMessage: "At least 4 characters are required for a search",
						},
					],
				},
				{
					name: "searchBtn",
					startRow: false,
					title: "Search",
					type: "button",
					accessKey: "Enter",
					click: function () {
						this.form.doSearch();
					},
				},
				{ name: "message", type: "blurb", startRow: true, colSpan: 3 },
			],
			doSearch: function () {
				if (this.validate()) {
					const message = this.getItem("message");
					message.setValue("");
					textSearchResults.filterData(textSearchForm.getValuesAsCriteria());
				}
			},
		});

		isc.ListGrid.create({
			ID: "textSearchResults",
			width: "100%",
			height: "100%",
			alternateRecordStyles: true,
			dataSource: "textSearch",
			dataFetchMode: "basic", // no paging
			wrapCells: true,
			fixedRecordHeights: false,
			canEdit: false,
			canFreezeFields: false,
			canGroupBy: false,
			canPickFields: false,
			canSort: false,
			fields: [
				{ name: "icon", align: "center", width: 30 },
				{ name: "doc", width: "15%" },
				{ name: "bizKey", width: "30%" },
				{ name: "excerpt", width: "55%" },
				{ name: "score", width: 75 },
				{ name: "data", width: 40, align: "center", linkText: "Data" },
				{ name: "content", width: 60, align: "center", linkText: "Content" },
			],
			dataProperties: {
				transformData: function (newData, dsResponse) {
					if (dsResponse.status >= 0) {
						const summary = newData.pop();
						const message = textSearchForm.getItem("message");
						let response = `Query took ${summary.time} seconds.`;
						if (summary.suggestion) {
							response += `  Did you mean <a href="#" onclick="var q = textSearchForm.getItem('query'); q.setValue('${summary.suggestion}'); q.focusInItem(); return false;">${summary.suggestion}</a>`;
						}
						message.setValue(response);
					}
				},
			},
		});
	},

	/**
	 * Pops up the search window.
	 */
	popupSearch: function () {
		isc.WindowStack.popup(null, "Text Search", true, [
			textSearchForm,
			textSearchResults,
		]);
		textSearchForm.focusInItem("query");
		textSearchForm.clearValues();
	},

	/**
	 * Shows the portal view.
	 */
	showPortal: function () {
		this.showListView(isc.Canvas.getById("details"));
		isc.ListView.showPortal();
	},

	/**
	 * Shows the help window.
	 * @param {string} url - the URL to the help documentation.
	 */
	showHelp: function (url) {
		const helpUrl = url || "https://skyvers.github.io/skyve-user-guide/";
		isc.BizUtil.popupFrame(helpUrl, "Skyve Help", 1024, 768);
	},
});
