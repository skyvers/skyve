package org.skyve.impl.report.freemarker;

import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.io.File;
import java.io.FileNotFoundException;
import java.io.FileOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;
import java.io.StringWriter;
import java.io.Writer;
import java.net.URL;
import java.nio.charset.StandardCharsets;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicInteger;

import javax.annotation.ParametersAreNonnullByDefault;

import org.apache.commons.beanutils.DynaBean;
import org.jsoup.Jsoup;
import org.jsoup.helper.W3CDom;
import org.skyve.CORE;
import org.skyve.content.MimeType;
import org.skyve.domain.Bean;
import org.skyve.domain.app.AppConstants;
import org.skyve.domain.app.admin.ReportDataset;
import org.skyve.domain.app.admin.ReportDataset.DatasetType;
import org.skyve.domain.app.admin.ReportParameter;
import org.skyve.domain.app.admin.ReportParameter.Type;
import org.skyve.domain.app.admin.ReportTemplate;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.types.DateOnly;
import org.skyve.domain.types.converters.Converter;
import org.skyve.metadata.controller.AllowedMethods;
import org.skyve.metadata.controller.Download;
import org.skyve.metadata.controller.DownloadAction;
import org.skyve.metadata.user.DocumentPermissionScope;
import org.skyve.persistence.DocumentQuery;
import org.skyve.report.ReportFormat;
import org.skyve.util.Util;
import org.slf4j.Logger;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.springframework.core.io.Resource;
import org.springframework.core.io.support.PathMatchingResourcePatternResolver;
import org.xhtmlrenderer.pdf.ITextOutputDevice;
import org.xhtmlrenderer.pdf.ITextRenderer;
import org.xhtmlrenderer.pdf.ITextUserAgent;

import com.lowagie.text.DocumentException;
import com.lowagie.text.pdf.BaseFont;

import freemarker.cache.ClassTemplateLoader;
import freemarker.cache.ConditionalTemplateConfigurationFactory;
import freemarker.cache.FileExtensionMatcher;
import freemarker.cache.MergingTemplateConfigurationFactory;
import freemarker.cache.OrMatcher;
import freemarker.cache.StringTemplateLoader;
import freemarker.cache.TemplateLoader;
import freemarker.core.Environment;
import freemarker.core.HTMLOutputFormat;
import freemarker.core.InvalidReferenceException;
import freemarker.core.TemplateConfiguration;
import freemarker.core.TemplateClassResolver;
import freemarker.template.Configuration;
import freemarker.template.DefaultObjectWrapper;
import freemarker.template.Template;
import freemarker.template.TemplateException;
import freemarker.template.TemplateExceptionHandler;
import freemarker.template.TemplateModel;
import freemarker.template.TemplateModelException;
import freemarker.template.Version;
import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Central utility for executing FreeMarker report templates and rendering PDF output.
 */
public final class FreemarkerReportUtil {
    private static final Logger LOGGER = SkyveLoggerFactory.getLogger(FreemarkerReportUtil.class);

	/**
	 * The FreeMarker version whose fixes that are not backward compatible apply.
	 */
	private static final Version VERSION = Configuration.VERSION_2_3_29;

	/**
	 * The configuration of project templates.
	 */
	private static Configuration cfg;
	/**
	 * The configuration of templates stored in <code>admin.ReportTemplate</code> rows, and of what they include.
	 */
	private static Configuration storedCfg;
	/**
	 * The object wrapper of {@link #storedCfg}, which applies {@link StoredTemplateMemberAccessPolicy}.
	 */
	private static DefaultObjectWrapper storedWrapper;
	/**
	 * The {@link AllowedMethods#version()} that {@link #storedWrapper}'s class introspection was last cleared for.
	 */
	private static final AtomicInteger STORED_WRAPPER_METHODS_VERSION = new AtomicInteger();
	private static PathMatchingResourcePatternResolver resolver;
	private static StringTemplateLoader strl;

	private FreemarkerReportUtil() {
		// disallow instantiation
	}

	/**
	 * Initializes the FreeMarker configurations, template loaders, and shared directives.
	 *
	 * <p>There are two configurations, alike but for where templates come from and how much of Java they reach:
	 * <ul>
	 * <li>The project configuration loads only project templates: those added in code, then those on the class path
	 * under <code>/modules</code> and <code>/templates</code>. They are rendered as before, with FreeMarker's default
	 * member access.</li>
	 * <li>The stored configuration also loads the templates stored as data in <code>admin.ReportTemplate</code> rows,
	 * which application users edit, ahead of the class path, as before. Everything rendered from one of its templates,
	 * the project templates it includes or imports and their macros included, reads Java objects through
	 * {@link StoredTemplateMemberAccessPolicy}, with <code>?new</code> and <code>?api</code> off.</li>
	 * </ul>
	 * FreeMarker fixes the object wrapper for a whole rendering from its main template, so a project template, which
	 * the project configuration renders, can never include or import a stored template, and a stored template never
	 * runs with the project's member access. {@link #getTemplate(String)} gives the stored template when a row is found
	 * under the name, and the project template otherwise.
	 */
	public static void init() {
		// Specify the source where the template files come from
		ClassLoader cl = Thread.currentThread().getContextClassLoader();
		ClassTemplateLoader ctl = new ClassTemplateLoader(cl, "/modules");
		ClassTemplateLoader ctl2 = new ClassTemplateLoader(cl, "/templates");
		// FreeMarker turns URL connection caching off only for loaders inside its own MultiTemplateLoader,
		// so do it here, or a redeploy can read stale or locked jars
		ctl.setURLConnectionUsesCaches(Boolean.FALSE);
		ctl2.setURLConnectionUsesCaches(Boolean.FALSE);
		SkyveDatastoreTemplateLoader sdtl = new SkyveDatastoreTemplateLoader();
		strl = new StringTemplateLoader();

		// Use a resolver based on the context class loader
		resolver = new PathMatchingResourcePatternResolver(cl);

		// Define multi-template loaders in the order we want templates discovered
		// (the sources record their loader, so that templates stored as data are marked by what was loaded)
		cfg = newConfiguration(new SkyveTemplateLoader(new TemplateLoader[] { strl, ctl, ctl2 }, null));
		storedCfg = newConfiguration(new SkyveTemplateLoader(new TemplateLoader[] { strl, sdtl, ctl, ctl2 }, sdtl));

		// Security: stored templates read only what StoredTemplateMemberAccessPolicy allows, and cannot reach the
		// wrapper's API. The wrapper is made with a public constructor so that its class introspection cache is its own,
		// and can be cleared when an application allows another method.
		storedWrapper = new StoredTemplateObjectWrapper(VERSION);
		storedWrapper.setMemberAccessPolicy(new StoredTemplateMemberAccessPolicy());
		storedWrapper.writeProtect();
		STORED_WRAPPER_METHODS_VERSION.set(AllowedMethods.version());
		storedCfg.setObjectWrapper(storedWrapper);
		storedCfg.setAPIBuiltinEnabled(false);
		storedCfg.setTemplateExceptionHandler(FreemarkerReportUtil::handleStoredTemplateException);
	}

	/**
	 * Fails a stored template's rendering with FreeMarker's error, adding, when the error is a member that could not
	 * be read, how a stored template may reach a method.
	 *
	 * @param e	The error, whose message names the member.
	 * @param env	The rendering.
	 * @param out	The output, which is not written to.
	 * @throws TemplateException	Always: the error, or an error with its message and the advice, caused by it.
	 */
	private static void handleStoredTemplateException(@Nonnull TemplateException e, @Nonnull Environment env, @Nonnull Writer out)
	throws TemplateException {
		String blamed = e.getBlamedExpressionString();
		if ((blamed != null) && ((e instanceof InvalidReferenceException) || (e instanceof TemplateModelException)) &&
				((blamed.indexOf('.', 1) >= 0) || (blamed.indexOf('[', 1) >= 0))) {
			throw new TemplateException(e.getMessageWithoutStackTop() +
											"\n\nA report template stored in admin.ReportTemplate reads only the properties of Skyve beans. If " +
											blamed + " names a method, it is refused unless the application allows it with " +
											"AllowedMethods.allow() in Customisations.registerAllowedMethods().",
											e,
											env);
		}
		throw e;
	}

	/**
	 * Creates a configuration with Skyve's settings and directives, over a template loader.
	 *
	 * @param loader	The loader.
	 * @return	The configuration.
	 */
	private static @Nonnull Configuration newConfiguration(@Nonnull SkyveTemplateLoader loader) {
		// Specify up to what FreeMarker version (here 2.3.29) to apply the fixes that are not 100%
		// backward-compatible. See the Configuration JavaDoc for details.
		Configuration result = new Configuration(VERSION);

		// Security: restrict the ?new built-in so attacker-controlled report templates
		// (admin.ReportTemplate documents, editable by the BasicUser role) cannot
		// instantiate arbitrary classes such as freemarker.template.utility.Execute
		// and achieve remote code execution.
		result.setNewBuiltinClassResolver(TemplateClassResolver.ALLOWS_NOTHING_RESOLVER);

		result.setTemplateLoader(loader);

		// From here we will set the settings recommended for new projects. These
		// aren't the defaults for backward compatibilty.

		// Set the preferred charset template files are stored in. UTF-8 is
		// a good choice in most applications:
		result.setDefaultEncoding(StandardCharsets.UTF_8.name());

		// Sets how errors will appear.
		// During web page *development* TemplateExceptionHandler.HTML_DEBUG_HANDLER is better.
		// result.setTemplateExceptionHandler(TemplateExceptionHandler.RETHROW_HANDLER);
		result.setTemplateExceptionHandler(TemplateExceptionHandler.HTML_DEBUG_HANDLER);

		// Don't log exceptions inside FreeMarker that it will thrown at you anyway:
		result.setLogTemplateExceptions(false);

		// Wrap unchecked exceptions thrown during template processing into TemplateException-s:
		result.setWrapUncheckedExceptions(true);

		// Do not fall back to higher scopes when reading a null loop variable:
		result.setFallbackOnNullLoopVariable(false);

		// associate all templates with the HTML extension to the HTML output format
		TemplateConfiguration tcHTML = new TemplateConfiguration();
		tcHTML.setOutputFormat(HTMLOutputFormat.INSTANCE);

		// and mark the project templates: directives evaluate expressions in the data mode in every other template
		result.setTemplateConfigurations(new MergingTemplateConfigurationFactory(
				new ConditionalTemplateConfigurationFactory(new OrMatcher(
						new FileExtensionMatcher("html"),
						new FileExtensionMatcher("htm")),
						tcHTML),
				new StoredTemplateConfigurationFactory()));

		// define shared variables for custom directives
		result.setSharedVariable("content", new ContentDirective());
		result.setSharedVariable("description", new DescriptionDirective());
		result.setSharedVariable("displayName", new DisplayNameDirective());
		result.setSharedVariable("dynamicImage", new DynamicImageDirective());
		result.setSharedVariable("format", new FormatDirective());
		result.setSharedVariable("image", new ImageDirective());
		result.setSharedVariable("resource", new ResourceDirective());
		result.setSharedVariable("sqlformat", new SqlFormatDirective());

		// define alias skyve date formats
		// Map<String, TemplateDateFormatFactory> customDateFormats = new HashMap<String, TemplateDateFormatFactory>();

		// TODO read the format string out of the customer selected converter
		// customDateFormats.put("skyveDate", new AliasTemplateDateFormatFactory("dd-MMM-yyyy"));
		// customDateFormats.put("skyveDateTime", new AliasTemplateDateFormatFactory("dd-MMM-yyyy hh:mm"));
		// customDateFormats.put("skyveTimestamp", new AliasTemplateDateFormatFactory("dd-MMM-yyyy HH:mm:ss a"));
		// result.setCustomDateFormats(customDateFormats);
		return result;
	}

	/**
	 * Adds a new in-memory String based template to the list of templates Freemarker will search
	 * for when attempting to resolve templates to merge.
	 * 
	 * @param templateName The name of the template, e.g. <code>myDynamicReport</code>
	 * @param templateMarkup The markup in the template, e.g. <code>"Hello ${user}"</code>
	 */
	public static void addTemplate(final @Nonnull String templateName, final @Nonnull String templateMarkup) {
		strl.putTemplate(templateName, templateMarkup);
	}

	/**
	 * Adds a new directive to the named TemplateModels already defined in the Freemarker configuration.
	 * 
	 * @param directiveName The name of the directive, e.g. <code>image</code>
	 * @param directive The TemplateModel directive instantiated implementation.
	 */
	public static void addDirective(@Nonnull final String directiveName, @Nonnull final TemplateModel directive) {
		cfg.setSharedVariable(directiveName, directive);
		storedCfg.setSharedVariable(directiveName, directive);
	}

	/**
	 * Creates a new Freemarker report and returns the merged output as a String, ready to be processed further.
	 * 
	 * @param bean The Skyve document where the report is located, e.g. <code>admin.User</code>
	 * @param reportName The name of the report in the report package of the document
	 * @param reportParameters Parameters/datasets to fill the report
	 * @return A String with the merged output of the template with the report parameters
	 * @throws Exception
	 */
	public static @Nonnull String createBeanReport(final @Nonnull Bean bean, final @Nonnull String reportName, final @Nullable Map<String, Object> reportParameters)
	throws Exception {
		// retrieve the report template
		Template template = getBeanReport(bean, reportName);

		// create the report
		try (StringWriter sw = new StringWriter()) {
			template.process(reportParameters, sw);
			return sw.toString();
		}
	}

	/**
	 * Creates a new Freemarker PDF report and writes the file to disk ready to be processed further (e.g. DownloadAction, sent via
	 * email).
	 * 
	 * @param bean The Skyve document where the report is located, e.g. <code>admin.User</code>
	 * @param reportName The name of the report in the report package of the document
	 * @param reportParameters Parameters/datasets to fill the report
	 * @param reportFilename The output filename of the report, excluding the file extension
	 * @return A temporary {@link File} pointing to the written out PDF report on disk
	 * @throws Exception
	 */
	public static @Nonnull File createBeanReportPDF(final @Nonnull Bean bean,
													final @Nonnull String reportName,
													final @Nullable Map<String, Object> reportParameters,
													final @Nonnull String reportFilename) throws Exception {
		// retrieve the report template
		Template template = getBeanReport(bean, reportName);

		// create the report
		return createReport(template, reportParameters, reportFilename);
	}

	/**
	 * Creates a new Freemarker report and returns the merged output as a String, ready to be processed further.
	 * 
	 * @param templateName The name of the report including the path relative to the project root, e.g.
	 *        <code>moduleName/reports/reportName.html</code>
	 * @param reportParameters Parameters/datasets to fill the report
	 * @return A String with the merged output of the template with the report parameters
	 * @throws Exception
	 */
	public static @Nonnull String createReport(final @Nonnull String templateName, final @Nullable Map<String, Object> reportParameters) throws Exception {
		// retrieve the report template
		Template template = getTemplate(templateName);

		// create the report
		try (StringWriter sw = new StringWriter()) {
			template.process(reportParameters, sw);
			return sw.toString();
		}
	}

	/**
	 * Creates a new Freemarker PDF report and writes the file to disk ready to be processed further (e.g. DownloadAction, sent via
	 * email).
	 * 
	 * @param templateName The name of the report including the path relative to the project root, e.g.
	 *        <code>moduleName/reports/reportName.html</code>
	 * @param reportParameters Parameters/datasets to fill the report
	 * @param reportFilename The output filename of the report, excluding the file extension
	 * @return A temporary {@link File} pointing to the written out PDF report on disk
	 * @throws Exception
	 */
	public static @Nonnull File createReportPDF(final @Nonnull String templateName, final @Nullable Map<String, Object> reportParameters, final @Nonnull String reportFilename)
	throws Exception {
		// retrieve the report template
		Template template = getTemplate(templateName);

		// create the report
		return createReport(template, reportParameters, reportFilename);
	}

	/**
	 * Executes a {@link ReportTemplate} which has been created and saved in the database using the
	 * parameters and datasets defined in the template or supplied here, and prepares it ready to
	 * serve in a {@link DownloadAction}.
	 * 
	 * @param reportName The template name of the report in the database, e.g. myReport.flth
	 * @param reportParameters An optional map of parameters which will replace any existing parameters already
	 *        defined in the report template
	 * @param format The output format of the report, CSV or PDF
	 * @param downloadFilename The filename of the report (without the file extension)
	 * @return A download to be returned from a {@link DownloadAction}
	 * @throws Exception
	 */
	public static @Nonnull Download downloadReport(final @Nonnull String reportName,
													final @Nullable Map<String, Object> reportParameters,
													final @Nonnull ReportFormat format,
													final @Nonnull String downloadFilename)
	throws Exception {
		final String reportOutput = runReport(reportName, reportParameters);

		// convert merged report output from String to an InputStream
		byte[] content = reportOutput.getBytes(StandardCharsets.UTF_8);

		// if CSV, return the stream
		if (format == ReportFormat.csv) {
			return new Download(String.format("%s.csv", downloadFilename), content, MimeType.csv);
		}

		// convert to PDF (writing to PDF requires an OutputStream)
		ByteArrayOutputStream baos = new ByteArrayOutputStream();
		generatePDFFromHTML(new ByteArrayInputStream(content), baos);

		return new Download(String.format("%s.pdf", downloadFilename), baos.toByteArray(), MimeType.pdf);
	}

	/**
	 * Generates a PDF from a HTML file
	 * 
	 * @param in An input stream containing the source HTML
	 * @param outputFile The file to write the resulting PDF file to
	 * @throws Exception
	 */
	public static void generatePDFFromHTML(@Nonnull InputStream in, @Nonnull File outputFile)
	throws Exception {
		try (OutputStream out = new FileOutputStream(outputFile)) {
			generatePDFFromHTML(in, out);
		}
	}

	/**
	 * Generates a PDF from a HTML file
	 *
	 * @param in An input stream containing the source HTML
	 * @param outputStream The outputStream to write the resulting PDF to
	 * @throws Exception
	 */
	public static void generatePDFFromHTML(@Nonnull InputStream in, @Nonnull OutputStream outputStream)
	throws Exception {
		ITextRenderer renderer = new ITextRenderer();
		ResourceLoaderUserAgent callback = new ResourceLoaderUserAgent(renderer.getOutputDevice(),
				renderer.getSharedContext().getDotsPerPixel());
		renderer.getSharedContext().setUserAgentCallback(callback);

		loadFonts(renderer);

		org.w3c.dom.Document doc = html5ParseDocument(in);

		renderer.createPDF(doc, outputStream);
	}

	/**
	 * Generates a PDF from a HTML file
	 * 
	 * @param url The path to the HTML file on the filesystem
	 * @param outputFile The file to write the resulting PDF file to
	 * @throws Exception
	 */
	public static void generatePDFFromHTML(@Nonnull String url, @Nonnull File outputFile)
			throws Exception {
		try (OutputStream os = new FileOutputStream(outputFile); InputStream in = new URL(url).openStream()) {
			ITextRenderer renderer = new ITextRenderer();
			ResourceLoaderUserAgent callback = new ResourceLoaderUserAgent(renderer.getOutputDevice(),
					renderer.getSharedContext().getDotsPerPixel());
			renderer.getSharedContext().setUserAgentCallback(callback);

			loadFonts(renderer);

			org.w3c.dom.Document doc = html5ParseDocument(in);

			renderer.createPDF(doc, os);
		}
	}
	
	/**
	 * Takes in an input stream and pases it through Jsoup so as to parse and clean up the html content.
	 * @param in
	 * @return a W3C Document
	 * @throws IOException
	 */
	private static @Nonnull org.w3c.dom.Document html5ParseDocument(final @Nonnull InputStream in) throws IOException {
		@SuppressWarnings("null") // FreemarkerReportUtilTest asserts that a null stream is rejected
		boolean inMissing = (in == null);
		if (inMissing) {
			throw new IllegalArgumentException("InputStream cannot be null");
		}
		org.jsoup.nodes.Document doc;

		doc = Jsoup.parse(in, StandardCharsets.UTF_8.name(), "");

		// Should reuse W3CDom instance if converting multiple documents.
		return new W3CDom().fromJsoup(doc);
	}

	/**
	 * Retrieves a document-scoped report template by module, document, and report name.
	 *
	 * @param bean Bean providing module/document context.
	 * @param reportName Report template name.
	 * @return The resolved FreeMarker template.
	 * @throws Exception If template lookup fails.
	 */
	public static @Nonnull Template getBeanReport(final @Nonnull Bean bean, final @Nonnull String reportName)
	throws Exception {
		final String templateName = String.format("%s/%s/reports/%s", bean.getBizModule(), bean.getBizDocument(), reportName);
		return lookUpTemplate(templateName);
	}

	/**
	 * Retrieves a template by name with customer permission scope applied: the template stored in an enabled
	 * <code>admin.ReportTemplate</code> row of that name, rendered with the stored templates' restricted member
	 * access, or else the project template of that name.
	 *
	 * @param templateName Template name/path.
	 * @return The resolved template.
	 * @throws DomainException If template lookup fails.
	 */
	public static @Nonnull Template getTemplate(final @Nonnull String templateName) {
		return CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.customer, p -> {
			try {
				return lookUpTemplate(templateName);
			}
			catch (IOException e) {
				throw new DomainException(e);
			}
		});
	}

	/**
	 * Looks a template up: the stored configuration's template when a stored row gave it, and the project
	 * configuration's template of that name otherwise.
	 *
	 * <p>The stored configuration decides by the source it loaded (see {@link StoredTemplateConfigurationFactory}), so a
	 * row that goes away meanwhile gives the project template, and a row that appears meanwhile cannot reach the project
	 * configuration, which has no stored loader.
	 *
	 * <p>Side effects: clears the stored wrapper's class introspection cache when an application has allowed another
	 * method since it was last cleared.
	 *
	 * @param templateName	The template name.
	 * @return	The template.
	 * @throws IOException	When no template has the name, or it cannot be loaded or parsed.
	 */
	private static @Nonnull Template lookUpTemplate(final @Nonnull String templateName) throws IOException {
		int methodsVersion = AllowedMethods.version();
		if (STORED_WRAPPER_METHODS_VERSION.getAndSet(methodsVersion) != methodsVersion) {
			storedWrapper.clearClassIntrospectionCache();
		}

		Template result = storedCfg.getTemplate(templateName);
		return StoredTemplateConfigurationFactory.isStored(result) ? result : cfg.getTemplate(templateName);
	}

	/**
	 * Lists what a report template stored in an <code>admin.ReportTemplate</code> row uses that stored templates are
	 * refused, without rendering it. The scan job calls this for each stored row.
	 *
	 * <p>It finds, by FreeMarker's own parse of the text:
	 * <ul>
	 * <li>a template that does not parse;</li>
	 * <li>every method called after a dot, <code>x.name(...)</code> or <code>(x.name)(...)</code>, whose name cannot
	 * be allowed on any class: not a getter name (<code>getX</code>, <code>isX</code>, or the dyna bean's
	 * <code>get</code>) and not a name allowed with {@link AllowedMethods#allow(Class, String)}; except a call on a
	 * namespace the template binds with <code>#import</code>, <code>&lt;#import "lib.ftlh" as f&gt;${f.money(1)}</code>
	 * or <code>${f.get('a.b')}</code>, which calls a library function (if the template also assigns that name a value,
	 * a call on it is still refused when the report runs);</li>
	 * <li>every method called through a key, <code>x[key](...)</code>, which cannot be checked;</li>
	 * <li>a key holding <code>.</code>, <code>[</code> or <code>(</code>, written as a string literal without
	 * interpolations, read with brackets or passed to <code>get</code>: <code>x['a.b']</code>, <code>x.get('a.b')</code>,
	 * <code>(x.get)('a.b')</code>, or <code>g('a.b')</code> after <code>&lt;#assign g = x.get&gt;</code> (the variable's
	 * last assignment before the call, in the text's order, being a <code>get</code> on something other than an imported
	 * namespace); a row refuses such a key (the check cannot tell a row from a map, so a map's key is reported too,
	 * although a map reads it);</li>
	 * <li>every use of <code>?new</code> and <code>?api</code>;</li>
	 * <li>all of these in the text <code>?interpret</code> runs, when that text is a string literal without
	 * interpolations, and a parse error in it; the text is parsed as when the report runs, with the output format in
	 * effect where <code>?interpret</code> is, and knows the namespaces the template imports and the variables it has
	 * assigned a <code>get</code> by then.</li>
	 * </ul>
	 *
	 * <p>It cannot find what depends on the type of a value at run time, because FreeMarker resolves members when it
	 * renders. A report that renders can still fail, naming the member, for:
	 * <ul>
	 * <li>a getter-named or allowed method called on an object that is not a Skyve bean, or not of the allowed class,
	 * such as <code>bean.geometry.getArea()</code>;</li>
	 * <li>a property read, <code>x.name</code>, on an object that is not a Skyve bean or a dyna bean (it may name a
	 * method, as in <code>&lt;#assign m = bean.save&gt;</code>, which is refused as well);</li>
	 * <li>a getter-named method called with arguments, <code>row.getText(1)</code> (only a dyna bean's
	 * <code>get(String)</code> takes one);</li>
	 * <li>a key made by an expression, <code>row.get("${a.b}")</code>, or a <code>get</code> reached other than after a
	 * dot or through a variable assigned it;</li>
	 * <li>text run with <code>?eval</code>, or with <code>?interpret</code> when the text is not a string literal without
	 * interpolations, which is made at run time (it renders with the same restrictions).</li>
	 * </ul>
	 * It also reports a library function called on a namespace reached other than through an <code>#import</code>
	 * name, such as <code>.namespace.f()</code>, <code>.main.f()</code> or <code>.get_optional_template(...).import()</code>,
	 * although such a call works.
	 *
	 * @param templateName	The template's name, for the messages.
	 * @param templateText	The template's markup.
	 * @return	One message per problem, each naming the template, the line and column, and the member, in the order
	 * 			found; empty when nothing is found.
	 * @throws IllegalStateException	When {@link #init()} has not been called, or this FreeMarker version cannot be
	 * 									checked.
	 */
	public static @Nonnull List<String> refusedMembers(final @Nonnull String templateName, final @Nonnull String templateText) {
		if (storedCfg == null) {
			throw new IllegalStateException("FreemarkerReportUtil.init() has not been called");
		}
		return StoredTemplateCheck.check(templateName, templateText, storedCfg);
	}

	/**
	 * Returns the <code>expression</code> parameter of each <code>&lt;@format&gt;</code> directive of a template stored
	 * as data, given as a string literal, as the template has it (between its quotes, a FreeMarker escape in it not
	 * undone), read from the tree FreeMarker's parser builds, so that a directive in a comment or in
	 * <code>#noparse</code> is not one. A directive in the text <code>?interpret</code> runs is included when that text
	 * is a string literal without interpolations, as that text has it; in text made when the report runs it cannot be
	 * found here, and the format directive refuses its expression then.
	 *
	 * @param templateName	The template's name, which picks its template configuration.
	 * @param templateText	The template's markup.
	 * @return	The parameters' texts, in order; empty when the template does not parse, which
	 * 			{@link #refusedMembers(String, String)} reports.
	 * @throws IllegalStateException	When {@link #init()} has not been called, or this FreeMarker version cannot be
	 * 									checked.
	 */
	public static @Nonnull List<String> formatExpressions(final @Nonnull String templateName, final @Nonnull String templateText) {
		if (storedCfg == null) {
			throw new IllegalStateException("FreemarkerReportUtil.init() has not been called");
		}
		return StoredTemplateCheck.formatExpressions(templateName, templateText, storedCfg);
	}

	/**
	 * Removes the template with the specified name if it was added earlier using {@link #addTemplate(String, String)}.
	 * 
	 * <p>
	 * Note that this method is not thread safe! Don't call it after FreeMarker has started
	 * using this template loader.
	 * </p>
	 * 
	 * @param templateName Exactly the key with which the template was added.
	 * @return Whether a template was found with the given key (and hence was removed now)
	 */
	public static boolean removeTemplate(final @Nonnull String templateName) {
		return strl.removeTemplate(templateName);
	}

	/**
	 * Executes a {@link ReportTemplate} which has been created and saved in the database using the
	 * parameters and datasets defined in the template.
	 * 
	 * @param reportName The template name of the report in the database, e.g. myReport.flth
	 * @param reportParameters An optional map of parameters which will replace any existing parameters already
	 *        defined in the report template
	 * @return A String with the merged output of the template with the report parameters
	 * @throws Exception
	 */
	@SuppressWarnings("java:S3776") // Complexity OK
	public static @Nonnull String runReport(final @Nonnull String reportName, final @Nullable Map<String, Object> reportParameters)
	throws Exception {
		// get the report template with the specified name
		ReportTemplate reportTemplate = retrieveReportTemplate(reportName);

		Map<String, Object> root = new HashMap<>();

		// if any parameters were passed in, overwrite any with the same name in the template
		List<? extends ReportParameter> parameters = reportTemplate.getParameters();
		if (reportParameters != null) {
			for (ReportParameter param : parameters) {
				if (reportParameters.containsKey(param.getName())) {
					if (Type.date == param.getType()) {
						Converter<DateOnly> dateConverter = CORE.getCustomer().getDefaultDateConverter();
						DateOnly date = (DateOnly) reportParameters.get(param.getName());
						param.setReportInputValue(dateConverter.toDisplayValue(date));
					} else {
						param.setReportInputValue((String) reportParameters.get(param.getName()));
					}
				}
			}
		}

		// put the parameters into the root
		root.put("reportParameters", parameters);

		// put all the datasets into the root
		for (ReportDataset dataset : reportTemplate.getDatasets()) {
			DatasetType type = dataset.getDatasetType();
			if (type != null) {
				switch (type) {
					case bizQL:
						List<Bean> results = dataset.executeQuery();
						if (results != null) {
							root.put(dataset.getDatasetName(), results);
						}
						break;
					case SQL:
						List<DynaBean> sqlResults = dataset.executeSQLQuery();
						if (sqlResults != null) {
							root.put(dataset.getDatasetName(), sqlResults);
						}
						break;
					case constant:
						root.put(dataset.getDatasetName(), dataset.getQuery());
						break;
					case classValue:
						List<DynaBean> beanResults = dataset.executeClass();
						if (beanResults != null) {
							root.put(dataset.getDatasetName(), beanResults);
						}
						break;
					default:
						throw new IllegalStateException(type + " is not catered for");
				}
			}
		}

		Template template = getTemplate(reportName);

		try (StringWriter sw = new StringWriter()) {
			return CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.customer, p -> {
				try {
					template.process(root, sw);
				}
				catch (TemplateException | IOException e) {
					throw new DomainException(e);
				}
				return sw.toString();
			});
		}
	}

	private static @Nonnull File createReport(final @Nonnull Template template, final @Nullable Map<String, Object> reportParameters, final @Nonnull String reportFilename)
	throws Exception {
		try (StringWriter sw = new StringWriter()) {
			template.process(reportParameters, sw);

			// write the output string to an input stream
			InputStream inputStream = new ByteArrayInputStream(sw.toString().getBytes(StandardCharsets.UTF_8));

			Path tempDir = Paths.get(Util.getContentDirectory(), "temp");
			tempDir.toFile().mkdirs();

			File pdfFile = tempDir.resolve(String.format("%s.pdf", reportFilename)).toFile();
			pdfFile.deleteOnExit();

			generatePDFFromHTML(inputStream, pdfFile);

			return pdfFile;
		}
	}

	/**
	 * Searches the fonts directory on the classpath for any true type fonts.
	 * 
	 * @return List of *.ttf font resources found in the fonts directory
	 * @throws IOException
	 */
	private static @Nonnull List<Resource> getFontResources() throws IOException {
		return Arrays.asList(resolver.getResources("classpath:fonts/*.ttf"));
	}

	/**
	 * Searches the fonts/unicode directory on the classpath for any unicode true type fonts.
	 * 
	 * @return List of *.ttf font resources found in the fonts directory
	 * @throws IOException
	 */
	private static @Nonnull List<Resource> getUnicodeFontResources() throws IOException {
		return Arrays.asList(resolver.getResources("classpath:fonts/unicode/*.ttf"));
	}

	/**
	 * Attempts to automatically load any fonts found in the fonts directory found on the classpath.
	 * 
	 * @param renderer The PDF Renderer to embed the font into
	 * @throws IOException
	 */
	private static void loadFonts(@Nonnull ITextRenderer renderer) throws IOException {
		// load any fonts found on the classpath in fonts/
		try {
			getFontResources().stream()
					.forEach(r -> {
						try {
							File f = r.getFile();
							renderer.getFontResolver().addFont(f.toString(), true);
							LOGGER.info("Loaded font for PDF: {}", r.getFilename());
						}
						catch (DocumentException | IOException e) {
							LOGGER.warn("Error loading font file: {}", r.getFilename(), e);
						}
					});

			// load any unicode fonts found on the classpath in fonts/unicode/
			getUnicodeFontResources().stream()
					.forEach(r -> {
						try {
							File f = r.getFile();
							// required to load unicode fonts
							renderer.getFontResolver().addFont(f.toString(), BaseFont.IDENTITY_H, true);
							LOGGER.info("Loaded unicode font for PDF: {}", r.getFilename());
						}
						catch (DocumentException | IOException e) {
							LOGGER.warn("Error loading unicode font file: {}", r.getFilename(), e);
						}
					});
		}
		catch (FileNotFoundException fnfe) {
			// fonts directory not defined or empty
			LOGGER.warn("Error loading fonts for report: {}", fnfe.getMessage());
		}
	}

	/**
	 * Retrieves a saved {@link ReportTemplate} with the specified name from the datastore.
	 * 
	 * This is not to be confused with {@link ReportService#getTemplate(String)} which retrieves
	 * the Freemarker markup for a report.
	 * 
	 * @param templateName The name of the report template to retrieve
	 * @return The ReportTemplate, if one is found
	 */
	private static @Nonnull ReportTemplate retrieveReportTemplate(final @Nonnull String templateName) {
		return CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.customer, p -> {
			DocumentQuery q = p.newDocumentQuery(AppConstants.ADMIN_MODULE_NAME, AppConstants.REPORT_TEMPLATE_DOCUMENT_NAME);
			q.getFilter().addEquals(AppConstants.TEMPLATE_NAME_ATTRIBUTE_NAME, templateName);
			ReportTemplate template = q.beanResult();
			if (template == null) {
				throw new DomainException(String.format("No report template with the name '%s' could be found", templateName));
			}

			return template;
		});
	}

	/**
	 * User-agent bridge used by Flying Saucer PDF rendering to resolve external resources
	 * (for example images and stylesheets) via the configured classpath and URL handling.
	 */
	@ParametersAreNonnullByDefault
	private static class ResourceLoaderUserAgent extends ITextUserAgent {
		private ResourceLoaderUserAgent(@Nonnull ITextOutputDevice outputDevice, int dotsPerPixel) {
			super(outputDevice, dotsPerPixel);
		}

		@Override
		protected @Nullable InputStream resolveAndOpenStream(@SuppressWarnings("null") @Nonnull String uri) {
			InputStream is = super.resolveAndOpenStream(uri);
			return is;
		}
	}
}
