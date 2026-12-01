# Refused links: say why, and offer the way to open them

Decided with Mike, 30 November and 1 December 2026, after the kitchen sink's inbox item for the Tags list (desktop only) was refused in PrimeFaces with a generic error.

## The idea

A refusal has one of two causes, and they need different answers.

- **Role:** the user has the access in no UX/UI. The work is not theirs, so an inbox provider should leave it out.
- **UX/UI:** the user has the access, but not in the UX/UI in use. The work is theirs, so it is never hidden: the user is told, and offered the way to open it.

The cockpit does not filter a provider's items: `count()` and the paging come from the provider, and would no longer agree.

## Decisions

1. **`User.canAccess(UserAccess)`**: whether the user has the access in at least one UX/UI. It and `canAccess(access, uxui)` tell the two causes apart. Built, on this branch, with the race fix in the user's access map (built apart and put in place when complete; and `ViewImpl.getAccesses` no longer adds to the view's own accesses, which every user shares).
2. **`UxUiSelector.switchable(UserAgentType, HttpServletRequest)`** returns the names of the UX/UIs the user could switch to; by default none. Only the application's selector knows which preferences it honours: downstream selectors choose by role, device and URL as well. skyve-war's returns `desktop` and `external`, and none on a phone, where the templates hide Switch mode. "Switch and open" is offered only for a UX/UI that is switchable, is not the one in use, has the access, and whose user may switch modes (`User.canSwitchMode()`).
3. **A refusal page** in place of the generic error page for an `AccessException`: it says the user cannot open this here, offers Go home and, where decision 2 allows, Switch and open. It names another UX/UI only where the user has access there, so it tells nothing about roles. With one UX/UI to switch to, the button says "Switch and open"; with several there is one button each, with the UX/UI's name.
4. **PrimeFaces lists check access before rendering**, as records do, so a refused list shows the refusal page rather than an empty grid and an error. Permission to read the list's document stays with the fetch: refusing a home list for it would lock the user out. A list fetch that is refused anyway gets a plain message and not the unexpected error with a reference.
5. **The security log keeps every refusal. The email is not sent when the user has the access in another UX/UI.**
6. **The panel keeps a link it cannot be sure of.** A selector can choose the UX/UI by the target's URL, so a link that the UX/UI in use cannot open stays a link, with the note "May not be available in this view"; the refusal page decides. A link that no UX/UI of the user's can open is plain text with "You don't have access to this". For an inbox item that is the provider's fault, and is logged as a warning that names the provider and the item. This applies to the links of inbox items, notifications, reminders and messages (a message's `links` is `{"<module>.<document>": {"module", "document", "access"}}`, at most 20 documents). A record opens by the module that owns its document, and a document's list by its default query, as their menu items do, unless only an access declared otherwise (a role's or a view's `<singularAccess>` of a module that references the document, or a `<documentAggregateAccess>`) opens it, or opens it in the UX/UI in use. Known limits: SmartClient's desktop opens a document's list by its default query only; the email digest links by the module stored with the thread.
7. **`Cockpit.canOpen(User, InboxLink)`** for providers: whether the link is valid and the user can open its target in some UX/UI. A provider calls it once per target (a document or a query), not once per row, and puts the answer in its SQL, in both `count()` and `items()`.
8. **What is checked**: the access map, and the document permission that the target's page checks. Never the record itself: no query per link. Row-level security and deleted records are left to the page. Each distinct target is checked once per request (in dev mode a refusal rebuilds the user's access map).
9. **Wait**: a second, fallback link on an inbox item.
10. The kitchen sink keeps its Tags item as the test case, and at least one SAIL run is with access control on.
11. **A menu item of a document gives its default query's list by the document's name too** (Mike, 1 December 2026): `?a=l&m=&q=<document>` opens that same query, and was refused in PrimeFaces to a user with the menu item. `AccessProcessor` adds the `documentAggregate` beside the `queryAggregate`, in the menu item's UX/UIs. A menu item of a query gives the query only, and one of a model gives the model, also when its document has a default query (it gave only that query; kitchen sink: Converters Numbers Model).

## Streams

| Stream | Owns |
|---|---|
| `access-refusal` | Decisions 2 to 5 and 10: skyve-core/ext (selector, exception, `EXT.checkAccess`), skyve-web Faces and SmartClient refusals, skyve-war selector and page, the run-skyve driver's access control switch |
| `access-links` | Decisions 6 to 8: `Cockpit.canOpen`, `CockpitServlet`, skyve-vue cockpit, the cockpit's i18n, Inbox SAIL |
