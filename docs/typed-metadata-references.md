# Typed Metadata References

`generateDomain` writes an enum for each kind of metadata a module declares, next to the module's domain classes. Each constant names one role, document, query or job, so code can refer to it without spelling out the module name and the metadata name as strings. A renamed or removed role, document, query or job then fails the build instead of failing, or quietly returning `false`, at run time.

```java
if (user.isInRole(AdminRole.SECURITY_ADMINISTRATOR)) { ... }

DocumentQuery q = CORE.getPersistence().newNamedDocumentQuery(AdminQuery.Q_CONTACTS);

JobMetaData job = AdminJob.J_BULK_USER_CREATION.toJob(customer);
EXT.getJobScheduler().runOneShotJob(job, bean, user);
```

The string forms are unchanged and are not deprecated. See [When to use strings](#when-to-use-strings).

## The generated enums

For a module named `admin`, in package `modules.admin.domain`:

| Enum | Lists | Implements | Name accessor | Resolves to |
|---|---|---|---|---|
| `AdminRole` | roles | `org.skyve.metadata.user.ModuleRole` | `roleName()` | `toRole()` → `Role` |
| `AdminDocument` | documents, including those the module references from other modules | `org.skyve.metadata.model.document.ModuleDocument` | `documentName()` | `toDocument()` → `Document` |
| `AdminQuery` | metadata (document) queries | `org.skyve.metadata.module.query.ModuleQuery` | `queryName()` | `toQuery()` → `MetaDataQueryDefinition` |
| `AdminBizQL` | BizQL queries | `org.skyve.metadata.module.query.ModuleBizQL` | `queryName()` | `toBizQL()` → `BizQLDefinition` |
| `AdminSQL` | SQL queries | `org.skyve.metadata.module.query.ModuleSQL` | `queryName()` | `toSQL()` → `SQLDefinition` |
| `AdminJob` | jobs | `org.skyve.metadata.module.ModuleJob` | `jobName()` | `toJob()` → `JobMetaData` |

- **Common parent.** All six interfaces extend `org.skyve.metadata.module.ModuleMember`, which adds `moduleName()` and `toModule()`.
- **Constant names** come from the metadata name, upper-cased with underscores between words. So `SecurityAdministrator` becomes `SECURITY_ADMINISTRATOR`, and `qContacts` becomes `Q_CONTACTS`.
- **Duplicate constants are refused.** If two names in a module give the same constant, such as `Read Only` and `ReadOnly`, generation fails and asks you to rename one.
- **Empty kinds are skipped.** A module with no jobs gets no `AdminJob`, and so on.
- **Clashing class names are dodged.** If a document in the module already has the enum's class name, the suffix is repeated, for example `AdminRoleRole`.

### Resolving to metadata

- **Two forms.** `toRole()`, `toDocument()` and the rest use the current user's customer, as `CORE.getCustomer()` does. Each also has a form that takes a `Customer`, for code with no current user, such as startup code, jobs and tests.
- **Missing names throw.** Both forms throw `MetaDataException` when the name does not resolve for that customer.

### Referenced documents

A module that references another module's document, such as `<document ref="Contact" moduleRef="admin" />` in `whosin`, gets a constant for it: `WhosinDocument.CONTACT`. It addresses the document through the referencing module, exactly as `("whosin", "Contact")` does. So `moduleName()` is `whosin`, while `toDocument().getOwningModuleName()` is `admin`.

## APIs that take them

Each of these sits beside the string form it replaces and calls it.

| Type | Methods |
|---|---|
| `User` | `isInRole(ModuleRole)`, `getScope(ModuleDocument)`, `canReadBean` and `canAccessContent` with a `ModuleDocument` |
| `Persistence` | `newDocumentQuery`, `retrieve` and `retrieveAndLock` with a `ModuleDocument`; `newNamedDocumentQuery(ModuleQuery)`, `newNamedBizQL(ModuleBizQL)`, `newNamedSQL(ModuleSQL)`, `newSQL(ModuleDocument, String query)`, `newNamedSQL(ModuleDocument, String queryName)`; the shared cache methods (`sharedCacheBean`, `sharedCacheCollection`, `evictSharedCache*`) with a `ModuleDocument` |
| `UserAccess` | `singular(ModuleDocument)`, `documentAggregate(ModuleDocument)`, `queryAggregate(ModuleQuery)`; `content`, `modelAggregate`, `previousComplete`, `report` and `dynamicImage` with `(ModuleDocument, String)` |
| `DataBuilder` | `build(ModuleDocument)`, `factoryBuild(ModuleDocument)` |
| `ChartBuilder` | `with(ModuleDocument)`, `withQuery(ModuleQuery)` |
| `EXT` | `standardBizExport(ModuleDocument)` |
| `NumberGenerator` | `next`, `nextInt` and `nextLong` with a `ModuleDocument` |
| `SingletonCachedBizlet` | `clear(ModuleDocument)` |
| `Tag` | `countDocument(ModuleDocument)` |
| `Util` | `getDocumentUrl(ModuleDocument)`, `getDocumentUrl(ModuleDocument, String bizId)`, `getCompleteSuggestions(ModuleDocument, String, String)`, `getDocumentAnchorUrl(ModuleDocument, String bizId, boolean, String)`, `getContentUrl(ModuleDocument, String binding, String contentId)`; `getContentImageUrl`, `getContentAnchorUrl`, `getContentAnchorWithImageUrl` and `getResourceUrl` with a `ModuleDocument` |
| `SQLDataAccess` | `newSQL(ModuleDocument, String query)`, `newNamedSQL(ModuleDocument, String queryName)` |
| `Binder` | `validateMessage(String, ModuleDocument)` |
| `DynamicBean` | `DynamicBean(ModuleDocument, Map)`, and the same constructor on its subclasses (`DynamicChildBean`, `DynamicHierarchicalBean`, `DynamicPersistentBean`, `DynamicPersistentChildBean`, `DynamicPersistentHierarchicalBean`, `ListModelRow`) |
| `SheetKey` | `SheetKey(ModuleDocument)`, `SheetKey(ModuleDocument, String collectionBinding)` |
| `Customer` | `getConstantDomainValues(Bizlet, ModuleDocument, Attribute)` |
| `Repository` | `getDataFactory(Customer, ModuleDocument)` |
| `OnDemandRepository` | `loadDocument`, `loadView`, `loadMetaDataAction`, `loadMetaDataBizlet` and the matching `*LastModifiedMillis` methods with a `ModuleDocument` after the customer name |
| `FluentModuleRole`, `FluentView` | `findReportAccess` and `removeReportAccess` with `(ModuleDocument, String reportName)`; the protected `from(ModuleDocument, String, Set)` on `FluentModuleRoleReportAccess` and `FluentViewReportAccess` |
| `RequestKey` | `documentListModel(ModuleDocument)` |
| `DocumentConverter` | `handles(ModuleDocument)`, which matches the names as given, so pass the owning module's constant |
| `AttachmentContent` | `AttachmentContent(String bizCustomer, ModuleDocument, String bizDataGroupId, String bizUserId, String bizId, String attributeName)`, which stores the names as given, so pass the owning module's constant |
| `Reporting` | `getMailAttachmentFromJasperReport(ModuleDocument, String reportName, Map)` |
| `TagManager` | `tag` and `untag` with `(String tagId, ModuleDocument, String taggedBizId)`, which store and match the names as given, so pass the owning module's constant (`untag(tagId, bean)` uses the bean's own module) |
| `ModulesUtil` (deprecated, `skyve-war`) | `lookupBean(ModuleDocument, String, Object)`, `getPersistentIdentifier(ModuleDocument)` |
| `ReferenceListModel` | the protected `ReferenceListModel(ModuleDocument, String)` constructor |
| `CSVLoader`, `POISheetLoader` | constructors taking a `ModuleDocument` in place of the module and document names; `setDocumentContext(ModuleDocument)` on `AbstractDataFileLoader` |
| `UtilImpl.ArchiveConfig` | `findArchiveDocConfig(ModuleDocument)`, which matches the names written in the archive configuration, so a referenced document is found only if the configuration names the referencing module; the `ArchiveDocConfig(ModuleDocument, String directory, int retainDeletedDocumentsDays)` constructor, which records the names as given, so pass the owning module's constant |

They take the interfaces, not the generated enums. So your own implementation works too, such as an enum of your own or a test double. For a job, resolve it with `toJob()` and pass the `JobMetaData` to `JobScheduler`. `scheduledJobName()` is the name a job schedule stores for it, such as `admin.jBackup`.

## Customer overrides

A customer module override (`customers/<customer>/modules/<module>/<module>.xml`) replaces the module's definition for that customer. It can add and remove roles, documents, queries and jobs. For each module a customer overrides, `generateDomain` writes the same enums for that customer's version of the module. They go in `customers.<customer>.modules.<module>.domain` with the same class names. For example, `customers.test.modules.test.domain.TestRole` lists `TEST_ROLE`, which only the `test` customer's override declares.

- **Customer code** can import the customer enums. A reference to metadata that the override removed then fails to compile.
- **Code shared across customers** should use the vanilla enums, and only for metadata every customer keeps.

### Customer domain generation

For every customer, `generateDomain` writes into `customers/<customer>/modules/`:

- **A `<Document>Override` class** in `<module>/domain/` for each document override that adds properties (attributes or conditions), overrides a narrowed document (see below) or has the customer's own hand-written extension.
- **A class for each new customer document**, in the same directory.
- **The customer ORM mapping** `orm.hbm.xml`, for the persistent documents the customer overrides or adds, and the documents connected to them (see [Which documents the customer mapping maps](#which-documents-the-customer-mapping-maps)). Its entity names are the customer name, module name and document name run together, such as `testtestOverrideAdds`. A customer whose overrides are all transient documents gets no mapping file.
- **The module's enums**, for every module override.

A customer with no module or document overrides and no customer roles gets no output at all.

### Which documents the customer mapping maps

A customer's mapping maps more than the documents the customer overrides or adds. From each of them it also maps, transitively and across modules:

- **its parent**, for a child document;
- **every persistent document with an association or collection to it**, and the whole hierarchy of such a document that is mapped polymorphically;
- **the documents of its child collections**;
- **its whole inheritance hierarchy**, from the document at its top (see [Overrides in an inheritance hierarchy](#overrides-in-an-inheritance-hierarchy)).

Each of these documents gets the customer's entity name, so the customer's users save, load and query its beans under that name, even though the customer doesn't override it. For example, the skyve-war `test` customer's mapping maps `OverrideReferrer`, which only refers to documents the customer overrides, as `testtestOverrideReferrer`. To see which documents a customer's mapping maps, list the `entity-name`s in the generated `customers/<customer>/modules/orm.hbm.xml`.

### Narrowed documents

When a customer's document override leaves out an attribute of the vanilla document, the document is narrowed:

- **The vanilla class becomes abstract** and loses that property.
- **A concrete `<Document>Vanilla` class** carries the dropped property. Customers without an override use it.
- **Every customer that overrides the document gets its own `<Document>Override`**, even if its override adds nothing, and its mapping maps that class.
- **An inverse and the reference it inverts stay unless there's an extension.** The generated accessors of a reference keep its inverse up to date, and the other way round, through the other document's vanilla class, which narrowing would leave without the property. So generation stops, whether validation is on or off, when a customer's override leaves out an inverse, or an association or collection that a vanilla inverse inverts, of a document without a hand-written extension. With an extension, which those classes are typed by and which inherits the property from `<Document>Vanilla`, the property can be left out, but every customer's override class then inherits it too.

### Hand-written extensions

- **A vanilla extension.** When the vanilla document has a hand-written `<Document>Extension`, a customer's `<Document>Override` extends that extension, and Skyve uses the `<Document>Override` for the customer.
- **A customer's own extension.** A customer with its own `customers/<customer>/modules/<module>/<Document>/<Document>Extension.java` always gets a `<Document>Override`, even if its override adds nothing. The `<Document>Override` is then abstract, the customer's extension must extend it, and Skyve and the customer's mapping use the customer's extension. The extension of a new customer document must extend the class generated for it, `customers.<customer>.modules.<module>.domain.<Document>`.
- **A narrowed document with an extension.** The hierarchy is `<Document>` <- `<Document>Vanilla` <- `<Document>Extension`. The generated `<Document>Vanilla` is abstract, like any generated class with an extension, and declares the dropped properties. The extension must extend it. Customers without an override get the extension, and the vanilla mapping maps it. A customer's `<Document>Override` inherits the dropped properties too, so it declares only the properties the vanilla document doesn't have.
- **The `extends` check.** Generation checks each hand-written extension's `extends` clause. A vanilla extension must name `<Document>Vanilla` while an override narrows the document, and the domain class otherwise. A customer's own extension must name its `<Document>Override`, or a new customer document's class. One that names the vanilla class or the vanilla extension instead compiles, but then fails in Hibernate when the application starts. With validation on, a wrong clause stops generation. With validation off (`generateDomain` with validation disabled, or `false` as the generator's first argument) it is printed as a warning and generation carries on, so you can regenerate while you fix the extension. An extension that extends a class of your own in between isn't checked.

### Generated classes and mappings

- **Generated class names aren't dodged.** Skyve finds the `<Document>Vanilla` and `<Document>Override` classes by name, so when one of them is generated, a document in the same module named like it, in any letter case, stops generation and asks you to rename it.
- **Customer classes refer to customer classes.** In a new customer document's class or a `<Document>Override`, a reference or inverse to a document for which the customer has a `<Document>Override` is typed as that `<Document>Override`, so the accessors can keep an inverse that only the customer's override declares up to date. Vanilla classes, and properties a `<Document>Override` inherits, keep the vanilla types. So does a property that references another document's enumeration: its enum is the one the class declaring the property sees, so a vanilla class's property has the vanilla enum, even in the mapping and at run time for a customer whose override of the other document declares the enumeration again.
- **A longer length widens the shared column.** When a customer's override gives an attribute a longer `<length>` than the vanilla document, the vanilla mapping uses the longest length, as the customers share the table.
- **An override can't change a type.** The vanilla mapping and each customer's map the same table and columns, and a customer's class inherits each vanilla property it keeps, with the vanilla Java type. So generation stops, whether validation is on or off, when a customer's override:
  - gives a vanilla attribute another type, such as `integer` for `text`. Types with the same Java type that are mapped the same way can be swapped, such as `memo` and `markup`, or `content` and `image`;
  - points a relation its class inherits at another document. A relation that the customer's `<Document>Override` declares itself, because another customer's override narrows it away, can point at another document only if it is an inverse or a child collection, whose key is in the other document's table; an association's column and a collection's join table are shared. As an inverse can only be narrowed away from a document with an extension, through which every override class inherits it, in practice only a child collection can;
  - changes the kind of a collection between `child` and `aggregation` or `composition`, as a child collection is keyed by the parent column of the child document's table and the others by a join table, or changes the kind of an association, as a composition's column is unique and an embedded association is stored in the embedded document's columns. A collection can change between `aggregation` and `composition`, which share the join table and differ only in what is cascaded;
  - declares a one-to-one or one-to-many inverse of a reference whose vanilla class is generated without an inverse of it, so lacks the `null<Reference>()` method the inverse's accessors call. Declare the inverse in the vanilla document too;
  - changes the enum of an enumeration its class inherits: the codes or Java identifiers of its values, its enum class, or the document whose class nests the enum, as when an enumeration that refers to another document's is declared in place, or the other way round. A value's Java identifier comes from its description unless the value is named, so a new description changes it too. An enumeration that the customer's `<Document>Override` declares itself, because another customer's override narrows it away, can have other values.

  Add an attribute of another name instead.
- **An inherited enumeration keeps the vanilla labels.** When a customer's override changes only the descriptions or the order of the values of an enumeration its class inherits, generation warns, naming the customer, document and attribute, and carries on. The customer's descriptions and order are ignored, and the vanilla enum's apply.

### Cleaning customer output

- **What is deleted.** Before writing, `generateDomain` deletes every file directly in `customers/<customer>/modules/<module>/domain/` and `customers/<customer>/domain/`, and `customers/<customer>/modules/orm.hbm.xml`, all below the generated source path. It then deletes the directories this leaves empty, up to `customers/<customer>/` and an empty `customers/`. So output for an override or role you remove disappears, and repeated runs give the same result.
- **Keep your own files elsewhere.** Files of your own in those directories are deleted too. Everything else under `customers/` is left alone, so a project whose generated source path is its source path keeps its customer metadata, resources and module overrides.
- **Blocked paths stop generation.** Before deleting anything, generation checks where it will write. It stops if something other than a generated file is in the way of a customer file, if a directory on the way is a file, or if `customers/` or a customer, `modules`, module or `domain` directory on the way is a symbolic link. Links are never followed, and a file left over from a document renamed only in letter case is replaced.

### Overrides in an inheritance hierarchy

When a customer overrides a document that extends another document, or that other documents extend, the customer mapping copies the whole hierarchy from the document at its top, with the customer's entity names, as the vanilla mapping is built. Each document in it maps the customer's version of the document: its `<Document>Override` if it has one, otherwise the vanilla class (or the `<Document>Vanilla` class of a narrowed document). Documents copied into a customer's mapping because an overridden document refers to them, is their parent or child, or is referred to by them, map their classes the same way.

Only a document that no other document extends can have a `<Document>Override`, because a generated subclass can't extend both the vanilla class and a customer class of its base. So generation stops, naming the customer, the document and what to do instead, when:

- a customer's override of a document that other documents extend adds properties - add them to the vanilla document, or to the overrides of the documents that extend it;
- a customer's override leaves out an attribute of a document that other documents extend - keep the attribute in the override and hide it in the customer's views;
- a new customer document - one with no vanilla document - extends another document, whatever its strategy, as the class generated for a new customer document can't extend another document's class - add it to the vanilla module, or declare the attributes it needs in it instead of extending;
- a customer's override makes a document that other persistent or mapped documents extend mapped, persistent or transient when the vanilla document is not, such as an override of a mapped base with `<persistent name="..."/>`, or, when both are persistent, changes its strategy (for a document that extends nothing, to or from single) or its table, or, when both are mapped, gives it a table or takes its table away - keep the vanilla document's persistence, strategy and table in the override (keep a mapped base mapped), or change the vanilla document. The documents that extend it are mapped by the vanilla document's persistence, in tables every customer shares: a mapped document's attributes are columns of their tables, and a persistent document's are in its own table, which theirs join or share. Before, a mapped base made persistent gave a customer `orm.hbm.xml` that did not load when a document extended it with the joined strategy, and its attributes were not saved for that customer when the extending document had no strategy; a joined base made single failed other customers' saves of the documents that extend it, a single base made joined gave a mapping that did not load, a base's table renamed failed the customer's saves of them, and a mapped base without a table given one stopped generation with a `NullPointerException`;
- a customer's override makes persistent a document that extends another and is transient in the vanilla module - keep it transient in the override, or change the vanilla document. No mapping of the hierarchy has it, so its saves failed.

## Customer roles

A customer can declare customer roles in `customer.xml` under `<roles>`. Each is a named bundle of module roles. For a customer that declares any, `generateDomain` writes `<Customer>CustomerRole` in `customers.<customer>.domain`. For example, `customers.test.domain.TestCustomerRole.TEST_MANAGER` names the `test` customer's `TestManager` role.

- **`CustomerRoleReference`** (`org.skyve.metadata.customer`) is the interface the enum implements. It has `customerName()`, `roleName()`, `toCustomer()` and `toRole()` → `CustomerRole`, which throw `MetaDataException` if the customer or the role doesn't exist.
- **`AssignableRole`** (`org.skyve.metadata.user`) is the common parent of `ModuleRole` and `CustomerRoleReference`. Its `assignedRoleName()` is the name a group or user role assignment stores: `module.Role` for a module role, such as `admin.BasicUser`, and the bare name for a customer role, such as `TestManager`.
- **`ModulesUtil.configureGroup(String, AssignableRole, AssignableRole...)`** configures a group with module and customer roles by reference. For example, `configureGroup("Managers", AdminRole.BASIC_USER, TestCustomerRole.TEST_MANAGER)`. It sits in the deprecated `ModulesUtil` for now, and moves when `ModulesUtil`'s group helpers get a home that isn't deprecated.
- **`isInRole` doesn't take customer roles.** Skyve expands a customer role into its module roles when the user signs in, so a user is only ever checked against module roles. Use `CustomerRoleReference` to assign roles, and `ModuleRole` to check them.

## When to use strings

Use the string forms when the name isn't fixed when the application is built:

- **Dynamic domains.** Documents and modules defined at run time, and metadata built with the fluent API.
- **Code that works with a customer's metadata at run time.** For example, code that iterates a customer's roles or documents.
- **Names held as data.** For example, a role name read from configuration or from a `{role:...}` expression.

## Testing with mocks

The typed overloads are `default` methods. A Mockito `mock(User.class)` doesn't run them: an unstubbed `isInRole(AdminRole.X)` returns `false`, even when `isInRole("admin", "X")` is stubbed. Stub the overload the code under test calls. With Skyve's Mockito setup, `mock(User.class, CALLS_REAL_METHODS)` can't run an interface's default methods. To exercise the delegation itself, mock an `abstract` class that implements the interface, with `CALLS_REAL_METHODS`.

- **Bare `any()` can be ambiguous.** A typed overload with as many parameters as an existing one, such as `newDocumentQuery(ModuleDocument)` next to `newDocumentQuery(Document)`, makes a stub or verification with a bare `any()` ambiguous, so it no longer compiles. The same goes for `Util.getDocumentUrl(any())` (next to `getDocumentUrl(Bean)`), `Binder.validateMessage(anyString(), any())` (next to `validateMessage(String, Document...)`), `newSQL(any(), anyString())` on `Persistence` and `SQLDataAccess` (next to `newSQL(Document, String)`) and `Repository.getDataFactory(any(), any())` (next to `getDataFactory(Customer, Document)`). Name the type, as in `any(Document.class)` or `any(ModuleDocument.class)`.
- **Enum classes and the repository.** `Enumeration.getImplementingType()` finds a generated enum through the bean class of its document, which the repository's `vtable` resolves. A test that installs no repository in `ProvidedRepositoryFactory` gets the enum of the vanilla domain class, as before, and a `MetaDataException` caused by a `ClassNotFoundException` if that class doesn't declare it. An enumeration that references another document's enumeration, with `documentRef` or `moduleRef`, still needs a repository to resolve the reference, and throws an `IllegalStateException` without one, as it always has. A test that installs a mocked repository must stub `vtable`, or an enum of a static document can't be found. `getImplementingType(Customer)` resolves for a given customer rather than the current user's.

## Upgrading

Work through this list when you upgrade a project to this version.

- **Regenerate the domain.** The generated classes and mappings change, so regenerate before you build. Generated classes and domain and action tests now address their own document through the module's document enum, as in `AdminDocument.CONTACT.toDocument(customer)` and `build(AdminDocument.CONTACT)`.
- **Stub the typed form in tests that mock `Persistence`.** The admin module and generated code now call the typed overloads; see [Testing with mocks](#testing-with-mocks).
- **Rename `*Ext` references.** The classes generated for customer overrides used to be named `<Document>Ext`. They are now `<Document>Vanilla` (the concrete vanilla class of a narrowed document, in `modules.<module>.domain`) and `<Document>Override` (a customer's override class, in `customers.<customer>.modules.<module>.domain`). Rename any hand-written references to the old classes, such as a customer extension's `extends` clause or a cast.
- **Customer domain generation now always runs.** It used to run only when you had created `src/generated/java/customers/<customer>/modules/` yourself. Now a customer override of a persistent document gets `customers/<customer>/modules/orm.hbm.xml`, and its beans are persisted under the customer's entity name, such as `testtestOverrideAdds`, instead of the vanilla `testOverrideAdds`. So are the beans of every document the mapping copies because it is connected to an overridden one (see [Which documents the customer mapping maps](#which-documents-the-customer-mapping-maps)); list them from the `entity-name`s in the generated mapping. Review:
  - hand-written HQL and BizQL that names entities;
  - second-level cache regions configured by entity name;
  - the schema, as a customer's override can add columns to the shared table, and a longer `<length>` in an override widens the shared column.
- **Narrowing breaks vanilla code that uses the dropped properties.** If a customer's override leaves out a vanilla attribute, the vanilla class becomes abstract and loses that attribute's accessors. Vanilla code that calls them, or `new <Document>()`, no longer compiles. Create beans with the generated `<Document>.newInstance()`, which makes the customer's bean class, and reach a dropped property through `<Document>Vanilla` or a binding, for the beans that have it.
- **An extension of a narrowed document must extend `<Document>Vanilla`.** Generation tells you, as an error with validation on and a warning with it off.
- **A customer's own extension must extend `<Document>Override`.** A customer's own `<Document>Extension` of an overridden document must extend the generated `<Document>Override`, and one of a new customer document the class generated for it. Generation tells you, as an error with validation on and a warning with it off.
- **Override beans are a subclass of the vanilla extension.** For a customer whose override of a document with a hand-written vanilla extension adds properties, or of a narrowed document, beans are of the generated `<Document>Override`, which extends the extension. Code that compares `getClass()` with the extension's class no longer matches for that customer; use `instanceof`.
- **New generation refusals.** Generation now stops, saying what to do, when:
  - a document is named like a generated `<Document>Vanilla` or `<Document>Override` class, in any letter case;
  - a customer's override of a document that other documents extend needs its own class;
  - a customer's override narrows a document that other documents extend;
  - a customer's override makes a document that other persistent or mapped documents extend mapped, persistent or transient when the vanilla document is not, or changes its strategy or table, or gives a mapped one a table or takes its table away, or makes persistent a document that extends another and is transient in the vanilla module (see [Overrides in an inheritance hierarchy](#overrides-in-an-inheritance-hierarchy));
  - a customer's override leaves out an inverse, or a reference a vanilla inverse inverts, of a document without a hand-written extension (see [Narrowed documents](#narrowed-documents));
  - a new customer document extends another document;
  - a customer's override gives a vanilla attribute another type, points a relation at another document where the shared table can't follow, changes the kind of a collection between child and joined or of an association, declares an inverse whose reference's vanilla class lacks the accessors it calls, or changes the enum of an enumeration its class inherits (see [Generated classes and mappings](#generated-classes-and-mappings)). A change to only the descriptions or order of an inherited enumeration's values is a warning, and the vanilla enum's apply;
  - a customer output path is blocked by a file that isn't generated, or runs through a symbolic link.
- **Customer output is deleted on every run.** Move any files of your own out of the generated customer `domain/` directories and `orm.hbm.xml`.
- **`DataBuilder` checks factory beans for an overriding customer.** For a customer that overrides the document, a factory method that returns the vanilla class is now used, but a bean it returns that isn't of the customer's bean class is discarded with a warning, and a random bean is built instead.
- **Data factories must return the bean class.** `DataBuilder` ignores a factory method that returns a document's generated domain class when the document has a hand-written extension, and now warns about it, once per method for each `DataBuilder`. The admin module's `TagFactory` and `JobFactory` returned `Tag` and `Job`, so they were never used; they now return `TagExtension` and `JobExtension`, so `DataBuilder` and the generated domain tests build tags and jobs with them. If your project has its own copy of the admin module, take the new factories, and change your own factories the same way.
- **Metadata lookups throw `MetaDataException`.**
  - `Module.getDocument` throws `MetaDataException` instead of `IllegalArgumentException` for a document the module doesn't declare or reference.
  - `Module.getJob` throws `MetaDataException` for a name that isn't a job's, instead of `ClassCastException`.
  - `Module.getMetaDataQuery`, `getBizQL`, `getSQL` and `getRole` return `null` for a name that isn't of their kind, instead of throwing `ClassCastException`. `getBizQL` and `getSQL` are now `@Nullable`; the new `getNullSafeBizQL` and `getNullSafeSQL` throw `MetaDataException` instead.
  - `Persistence.newNamedBizQL` and `newNamedSQL`, and `SQLDataAccess.newNamedSQL`, throw `MetaDataException`, naming the query and module, for a name that isn't a BizQL or SQL query's.
  - A module's query that refers to another module's BizQL or SQL query (`BizQLReferenceImpl` and `SQLReferenceImpl`) throws `MetaDataException` when the query it refers to doesn't exist or isn't of that kind.
- **Eviction loads metadata again.** `evictCachedMetaData` now puts the evicted keys back, so evicted metadata is loaded again on next access instead of being missing.
- **Bean and enum classes are cached per customer.** Outside dev mode, a document caches its bean class for each customer, and an enumeration its enum class. Code that changes classes or the repository's `vtable` while the application runs must evict cached metadata for the change to be seen.
- **Repository implementers: `vtable` takes a `null` customer name.** `ProvidedRepository.vtable(String, String)` is called with a `null` customer name for the vanilla key, as for a document's vanilla bean class. Skyve's repositories already handled it; make sure your own does.
- **Tests that mock the repository.** Enum classes are now found through the repository; see [Testing with mocks](#testing-with-mocks).
