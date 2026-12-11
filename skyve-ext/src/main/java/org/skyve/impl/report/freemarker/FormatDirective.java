package org.skyve.impl.report.freemarker;

import java.io.IOException;
import java.io.Writer;
import java.util.Iterator;
import java.util.Map;

import org.skyve.CORE;
import org.skyve.domain.Bean;
import org.skyve.util.Binder;
import org.skyve.util.OWASP;

import freemarker.core.Environment;
import freemarker.template.TemplateBooleanModel;
import freemarker.template.TemplateDirectiveBody;
import freemarker.template.TemplateDirectiveModel;
import freemarker.template.TemplateException;
import freemarker.template.TemplateModel;
import freemarker.template.TemplateModelException;
import freemarker.template.TemplateScalarModel;
import freemarker.template.utility.DeepUnwrap;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * FreeMarker user-defined directive that performs a Skyve display format on the specified value.
 *
 * <p>
 * <b>Directive info</b>
 * </p>
 *
 * <p>
 * Directive parameters:
 * <ul>
 * <li><code>bean</code>: The bean which the attribute to format belongs to
 * <li><code>binding</code>: The attribute name to format, can be a compound binding
 * <li><code>expression</code>: The expression to format, must supply either expression or <code>binding</code>, not both.
 * The expression is formatted with full expressions by
 * {@link org.skyve.util.Binder#formatMessage(String, org.skyve.domain.Bean...)} only when the main template and the
 * template that calls the directive are both project templates, as {@link StoredTemplateConfigurationFactory} marks
 * them. In any other template, such as one stored as data in an <code>admin.ReportTemplate</code> row, it is formatted
 * with {@link org.skyve.util.Binder#formatMessageData(String, org.skyve.domain.Bean...)}, which refuses method calls
 * and reflection in <code>el:</code> and <code>rtel:</code> expressions and the binding segment <code>class</code>.
 * Limit: a macro in a project template that passes its parameter to <code>expression</code> formats it with full
 * expressions when a project template is the main template, even if a stored template it includes calls the macro, so
 * a project macro must not pass a parameter to <code>expression</code>.
 * <li><code>escape</code>: Boolean (Optional), to explicitly turn off HTML escaping on (on by default)
 * </ul>
 * <p>
 * Loop variables: None
 * <p>
 * Directive nested content: No
 * 
 * <p>
 * Usage: <code><@format bean=fund binding="dateEff" /></code>.
 * </p>
 */
public class FormatDirective implements TemplateDirectiveModel {

	private static final String PARAM_NAME_BEAN = "bean";
	private static final String PARAM_NAME_BINDING = "binding";
	private static final String PARAM_NAME_EXPRESSION = "expression";
	private static final String PARAM_ESCAPE = "escape";

	/**
	 * Writes the bean's display value of the binding, or the bean formatted with the expression (in the data mode
	 * unless the main and the current template are both project templates).
	 *
	 * @throws org.skyve.impl.bind.RefusedExpressionException	when the expression is refused in a stored template
	 */
	@SuppressWarnings({"rawtypes", "java:S3776"}) // Complexity OK
	@Override
	public void execute(@SuppressWarnings("null") @Nonnull Environment env,
						@SuppressWarnings("null") @Nonnull Map params,
						@SuppressWarnings("null") @Nonnull TemplateModel[] loopVars,
						@Nullable TemplateDirectiveBody body)
			throws TemplateException, IOException {
		if (params.isEmpty()) {
			throw new TemplateModelException("This directive requires parameters.");
		}

		if (loopVars.length != 0) {
			throw new TemplateModelException("This directive doesn't allow loop variables.");
		}

		// If there is non-empty nested content:
		if (body != null) {
			throw new TemplateModelException("This directive doesn't allow nested content.");
		}

		// process the parameters
		Bean beanParam = null;
		String bindingParam = null;
		String expressionParam = null;
		boolean escapeParam = true;

		Iterator paramIter = params.entrySet().iterator();
		while (paramIter.hasNext()) {
			Map.Entry ent = (Map.Entry) paramIter.next();

			String paramName = (String) ent.getKey();
			TemplateModel paramValue = (TemplateModel) ent.getValue();

			if (paramName.equals(PARAM_NAME_BEAN)) {
				// unwrap to try get the skyve object
				Object beanObj = DeepUnwrap.permissiveUnwrap(paramValue);
				if (beanObj == null) {
					throw new TemplateModelException("Parameter '" + PARAM_NAME_BEAN + "' cannot be null.");
				}
				if (!(beanObj instanceof Bean)) {
					throw new TemplateModelException(String.format("The '%s' parameter must be a Skyve bean.", PARAM_NAME_BEAN));
				}
				beanParam = (Bean) beanObj;
			} else if (paramName.equals(PARAM_NAME_BINDING)) {
				if (!(paramValue instanceof TemplateScalarModel)) {
					throw new TemplateModelException(String.format("The '%s' parameter must be a String.", PARAM_NAME_BINDING));
				}
				bindingParam = ((TemplateScalarModel) paramValue).getAsString();
			} else if (paramName.equals(PARAM_NAME_EXPRESSION)) {
				if (!(paramValue instanceof TemplateScalarModel)) {
					throw new TemplateModelException(String.format("The '%s' parameter must be a String.", PARAM_NAME_EXPRESSION));
				}
				expressionParam = ((TemplateScalarModel) paramValue).getAsString();
				if (expressionParam != null && bindingParam != null) {
					throw new TemplateModelException(
							String.format("Only supply '%s' or '%s', not both.", PARAM_NAME_BINDING, PARAM_NAME_EXPRESSION));
				}
			} else if (paramName.equals(PARAM_ESCAPE)) {
				if (paramValue instanceof TemplateBooleanModel bool) {
					escapeParam = bool.getAsBoolean();	
				} else if(paramValue instanceof TemplateScalarModel scalar) {
					escapeParam = Boolean.parseBoolean(scalar.getAsString());
				} else {
					throw new TemplateModelException(String.format("The '%s' parameter must be a boolean.", PARAM_ESCAPE));
				}
			} else {
				throw new TemplateModelException(
						"Unsupported parameter: " + paramName);
			}
		}

		// do the actual directive execution
		try (Writer out = env.getOut()) {
			if (beanParam != null) {
				String display = null;
				// get display based on attribute type
				if(bindingParam != null) {
					display = Binder.getDisplay(CORE.getCustomer(), beanParam, bindingParam);
				} else if (expressionParam != null) {
					// format message based on expression, as data unless both templates are project templates
					display = (StoredTemplateConfigurationFactory.isStored(env.getMainTemplate()) ||
									StoredTemplateConfigurationFactory.isStored(env.getCurrentTemplate())) ?
								Binder.formatMessageData(expressionParam, beanParam) :
								Binder.formatMessage(expressionParam, beanParam);
				}

				if (display != null) {
					if (escapeParam) {
						display = OWASP.escapeHtml(display);
					}
					
					// replace /n with <br/>
					display = display.replace("\n", "<br/>");
					
					out.write(display);
				}
			}
		}
	}
}
