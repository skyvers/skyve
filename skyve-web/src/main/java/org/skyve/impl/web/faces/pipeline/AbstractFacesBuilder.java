package org.skyve.impl.web.faces.pipeline;

import org.owasp.encoder.Encode;
import org.primefaces.component.column.Column;
import org.primefaces.component.message.Message;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.metadata.view.HorizontalAlignment;
import org.skyve.impl.metadata.view.LayoutUtil;
import org.skyve.impl.web.faces.FacesUtil;
import org.skyve.impl.web.faces.views.FacesView;
import org.skyve.metadata.view.TextOutput.Sanitisation;
import org.skyve.util.OWASP;
import org.skyve.web.UserAgentType;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.el.ELContext;
import jakarta.el.ExpressionFactory;
import jakarta.el.ValueExpression;
import jakarta.faces.application.Application;
import jakarta.faces.component.UIComponent;
import jakarta.faces.component.html.HtmlPanelGroup;
import jakarta.faces.context.FacesContext;

@SuppressWarnings("java:S1192") // Repeated literals are deliberate JSF attribute/output fragments.
public abstract class AbstractFacesBuilder {
	protected static final Integer ONE_HUNDRED = Integer.valueOf(100);

	protected static final String PROCESS_KEY = "process";
	protected static final String UPDATE_KEY = "update";

	// NOTE:- Any of this protected state needs to be set in the ComponentBuilderChain and LayoutBuilderChain.
	//			Otherwise the protected utility methods in this class that rely on this state wont work.
	
	protected FacesContext fc = FacesContext.getCurrentInstance();
	protected Application a = fc.getApplication();
	protected ExpressionFactory ef = a.getExpressionFactory();
	protected ELContext elc = fc.getELContext();
	protected String managedBeanName = "skyve";
	protected FacesView managedBean;
	protected String process = "@form";
	protected String update = "@(form)";
	protected UserAgentType userAgentType;

	/**
	 * Escapes metadata-owned text before assigning it to a PrimeFaces text boundary.
	 *
	 * @param value metadata text after localisation and expression resolution
	 * @param escape {@code true} to HTML-escape before component assignment;
	 *        {@code false} to allow trusted markup
	 * @return escaped text, or {@code null} when {@code value} is {@code null}
	 */
	protected static @Nullable String escapeFacesText(@Nullable String value, boolean escape) {
		if (value == null) {
			return null;
		}
		return escape ? OWASP.escapeHtml(value) : value;
	}

	/**
	 * Escapes metadata-owned text before concatenating it into a hand-built HTML attribute.
	 *
	 * <p>The metadata HTML escaping decision is applied first, then HTML attribute
	 * syntax escaping is always applied so quotes and delimiters cannot break out of
	 * the surrounding attribute.
	 *
	 * @param value metadata text after localisation and expression resolution
	 * @param escape {@code true} to HTML-escape first; {@code false} to allow
	 *        trusted markup in the attribute value
	 * @return escaped attribute content, or {@code null} when {@code value} is {@code null}
	 */
	protected static @Nullable String escapeFacesAttribute(@Nullable String value, boolean escape) {
		String htmlDecision = escapeFacesText(value, escape);
		return (htmlDecision == null) ? null : Encode.forHtmlAttribute(htmlDecision);
	}

	/**
	 * Strips markup from metadata-owned text before assigning it to a plain text
	 * PrimeFaces boundary such as browser {@code title} attributes.
	 *
	 * @param value metadata text after localisation and expression resolution
	 * @return sanitised plain text, or {@code null} when {@code value} is {@code null}
	 */
	protected static @Nullable String sanitiseFacesText(@Nullable String value) {
		return OWASP.unescapeHtmlChars(OWASP.sanitise(Sanitisation.text, value));
	}
	
	/**
	 * Sets the managed bean name used for generated EL expressions.
	 *
	 * @param managedBeanName the managed bean name, or {@code null} to keep the current one
	 */
	public void setManagedBeanName(@Nullable String managedBeanName) {
		if (managedBeanName != null) {
			this.managedBeanName = managedBeanName;
		}
		// Do nothing if this is being executed through SAIL
		if (FacesUtil.isRealFacesContext()) {
			managedBean = (FacesView) FacesUtil.getNamed(this.managedBeanName);
		}
	}
	
	/**
	 * Injects the managed bean instance used when running under SAIL.
	 *
	 * @param managedBean the SAIL managed bean
	 */
	public void setSAILManagedBean(@Nullable FacesView managedBean) {
		this.managedBean = managedBean;
	}
	
	/**
	 * Sets the PrimeFaces process expression for generated action components.
	 *
	 * @param process the process expression
	 */
	public void setProcess(@Nullable String process) {
		if (process != null) {
			this.process = process;
		}
	}
	/**
	 * Sets the PrimeFaces update expression for generated action components.
	 *
	 * @param update the update expression
	 */
	public void setUpdate(@Nullable String update) {
		if (update != null) {
			this.update = update;
		}
	}
	/**
	 * Sets the user agent type used by downstream component builders.
	 *
	 * @param userAgentType the current user agent type
	 */
	public void setUserAgentType(@Nullable UserAgentType userAgentType) {
		this.userAgentType = userAgentType;
	}

	/**
	 * Assigns a component ID, generating one when no widget ID is supplied.
	 *
	 * @param component the component to assign an ID to
	 * @param widgetId the optional widget ID
	 */
	protected void setId(@Nonnull UIComponent component, @Nullable String widgetId) {
		component.setId((widgetId == null) ? managedBean.nextId() : widgetId);
	}
	
	/**
	 * Applies disabled-state value expressions for widget-level and form-level conditions.
	 *
	 * @param component the component to update
	 * @param disabledCondition the optional widget disabled condition
	 * @param formDisabledCondition the optional form disabled condition
	 */
	protected void setDisabled(@Nonnull UIComponent component, @Nullable String disabledCondition, @Nullable String formDisabledCondition) {
		if (disabledCondition != null) {
			if (formDisabledCondition == null) {
				component.setValueExpression("disabled", createValueExpressionFromCondition(disabledCondition, null));
			}
			else {
				component.setValueExpression("disabled", createOredValueExpressionFromConditions(new String[] {disabledCondition, formDisabledCondition}));
			}
		}
		else if (formDisabledCondition != null) {
			component.setValueExpression("disabled", createValueExpressionFromCondition(formDisabledCondition, null));
		}
	}

	/**
	 * Applies disabled-state value expressions for a widget-level condition using a data-widget variable.
	 *
	 * @param component the component to update
	 * @param dataWidgetVar the data-widget variable name, or {@code null} outside a data widget,
	 * 						in which case the condition is evaluated against the current bean
	 * @param disabledCondition the optional widget disabled condition
	 * @param formDisabledCondition the optional form disabled condition, always evaluated against the current bean
	 */
	protected void setDisabled(@Nonnull UIComponent component, @Nullable String dataWidgetVar, @Nullable String disabledCondition, @Nullable String formDisabledCondition) {
		if ((dataWidgetVar == null) || (disabledCondition == null)) {
			// not in a data widget, or only a form condition, so the conditions apply to the current bean
			setDisabled(component, disabledCondition, formDisabledCondition);
		}
		else {
			StringBuilder fragment = new StringBuilder(64);
			if (String.valueOf(true).equals(disabledCondition) || String.valueOf(false).equals(disabledCondition)) {
				fragment.append(disabledCondition);
			}
			else {
				@SuppressWarnings("null") // if dataWidgetVar is not null, then sanitised is not null
				@Nonnull String row = BindUtil.sanitiseBinding(dataWidgetVar);
				fragment.append(createConditionFragment(row, disabledCondition));
			}
			if (formDisabledCondition != null) {
				// the form belongs to the view, not the row
				fragment.append(" or ").append(createOredValueExpressionFragmentFromConditions(new String[] {formDisabledCondition}));
			}
			component.setValueExpression("disabled", createValueExpressionFromFragment(null,
																						false,
																						fragment.toString(),
																						false,
																						null,
																						Boolean.class,
																						false,
																						Sanitisation.none));
		}
	}

	/**
	 * Applies a rendered expression from an invisible condition.
	 *
	 * @param component the component to update
	 * @param invisibleCondition the optional invisible condition
	 * @param extraELToAnd extra EL condition appended using logical AND
	 */
	protected void setInvisible(@Nonnull UIComponent component, @Nullable String invisibleCondition, @Nullable String extraELToAnd) {
		if (invisibleCondition != null) {
			String visible = BindUtil.negateCondition(invisibleCondition);
			if (visible == null) { // never null for a non-null condition
				throw new IllegalStateException("Invisible condition " + invisibleCondition + " has no negation");
			}
			component.setValueExpression("rendered", createValueExpressionFromCondition(visible, extraELToAnd));
		}
	}

	/**
	 * Applies a rendered expression from an invisible condition using a data-widget variable.
	 *
	 * @param component the component to update
	 * @param dataWidgetVar the data-widget variable name, or {@code null} outside a data widget,
	 * 						in which case the condition is evaluated against the current bean
	 * @param invisibleCondition the optional invisible condition
	 * @param extraELToAnd extra EL condition appended using logical AND
	 */
	protected void setInvisible(@Nonnull UIComponent component, @Nullable String dataWidgetVar, @Nullable String invisibleCondition, @Nullable String extraELToAnd) {
		if ((dataWidgetVar == null) ||
				String.valueOf(true).equals(invisibleCondition) ||
				String.valueOf(false).equals(invisibleCondition)) {
			// not in a data widget, so the condition applies to the current bean, or a boolean literal, which needs no bean
			setInvisible(component, invisibleCondition, extraELToAnd);
		}
		else if (invisibleCondition != null) {
			@SuppressWarnings("null") // if invisibleCondition is not null, then its negation is not null
			final @Nonnull String visible = BindUtil.negateCondition(invisibleCondition);
			if (isInlineCondition(visible)) {
				@SuppressWarnings("null") // if dataWidgetVar is not null, then sanitised is not null
				@Nonnull String row = BindUtil.sanitiseBinding(dataWidgetVar);
				component.setValueExpression("rendered",  createValueExpressionFromFragment(null,
																								false,
																								createConditionFragment(row, visible),
																								false,
																								extraELToAnd,
																								Boolean.class,
																								false,
																								Sanitisation.none));
			}
			else {
				component.setValueExpression("rendered",  createValueExpressionFromFragment(dataWidgetVar,
																								true,
																								visible,
																								false,
																								extraELToAnd,
																								Boolean.class,
																								false,
																								Sanitisation.none));
			}
		}
	}

	/**
	 * Applies text-alignment style class when alignment is configured.
	 *
	 * @param component the component to update
	 * @param textAlignment the requested alignment
	 */
	protected void setTextAlign(@Nonnull UIComponent component, @Nullable HorizontalAlignment textAlignment) {
		if (textAlignment != null) {
			component.setValueExpression("styleClass", ef.createValueExpression(textAlignment.toTextAlignmentString(), String.class));
		}
	}
	
	/**
	 * Applies width/height styling without a specialised text-alignment target attribute.
	 *
	 * @param component the component to style
	 * @param existingStyle existing inline style text
	 * @param pixelWidth fixed width in pixels
	 * @param responsiveWidth responsive width unit
	 * @param percentageWidth width in percent
	 * @param pixelHeight fixed height in pixels
	 * @param percentageHeight height in percent
	 * @param defaultPercentageWidth default percentage width when no width is specified
	 */
	@SuppressWarnings("java:S107") // Long parameter list preserves the existing framework/API contract.
	protected final void setSizeAndTextAlignStyle(@Nonnull UIComponent component,
													@Nullable String existingStyle, 
													@Nullable Integer pixelWidth, 
													@Nullable Integer responsiveWidth,
													@Nullable Integer percentageWidth,
													@Nullable Integer pixelHeight, 
													@Nullable Integer percentageHeight, 
													@Nullable Integer defaultPercentageWidth) {
		setSizeAndTextAlignStyle(component, existingStyle, pixelWidth, responsiveWidth, percentageWidth, pixelHeight, percentageHeight, defaultPercentageWidth, null, null, null);
	}
	
	/**
	 * Applies width/height and optional text-alignment styling to a component.
	 *
	 * @param component the component to style
	 * @param existingStyle existing inline style text
	 * @param pixelWidth fixed width in pixels
	 * @param responsiveWidth responsive width unit
	 * @param percentageWidth width in percent
	 * @param pixelHeight fixed height in pixels
	 * @param percentageHeight height in percent
	 * @param defaultPercentageWidth default percentage width when no width is specified
	 * @param textAlign optional text alignment
	 * @param specialTextAlignStyleAttributeName optional style attribute name for text alignment
	 * @param rightPaddingIfNecessary optional right padding applied for right alignment
	 */
	@SuppressWarnings({"java:S107", "java:S3776"}) // Long parameter list preserves the existing framework/API contract; complexity OK.
	protected void setSizeAndTextAlignStyle(@Nonnull UIComponent component,
												@Nullable String existingStyle, 
												@Nullable Integer pixelWidth, 
												@Nullable Integer responsiveWidth,
												@Nullable Integer percentageWidth,
												@Nullable Integer pixelHeight, 
												@Nullable Integer percentageHeight, 
												@Nullable Integer defaultPercentageWidth,
												@Nullable HorizontalAlignment textAlign,
												@Nullable String specialTextAlignStyleAttributeName, // if null, "style" is used.
												@Nullable String rightPaddingIfNecessary) {
		StringBuilder style = new StringBuilder(64);
		boolean noWidth = true;
		if (existingStyle != null) {
			style.append(existingStyle);
		}
		if (pixelWidth != null) {
			noWidth = false;
			style.append("width:").append(pixelWidth).append("px");
		} 
		else if (responsiveWidth != null) {
			noWidth = false;
			style.append("width:");
			style.append(LayoutUtil.responsiveWidthToPercentageWidth(responsiveWidth.doubleValue()));
			style.append('%');
		}
		else if (percentageWidth != null) {
			noWidth = false;
			style.append("width:").append(percentageWidth).append('%');
		}
		if (noWidth && (defaultPercentageWidth != null)) {
			style.append("width:").append(defaultPercentageWidth).append('%');
		}
		if (pixelHeight != null) {
			if (! style.isEmpty()) {
				style.append(';');
			}
			style.append("height:").append(pixelHeight).append("px");
		}
		else if (percentageHeight != null) {
			if (! style.isEmpty()) {
				style.append(';');
			}
			style.append("height:").append(percentageHeight).append("%");
		}
		if (textAlign != null) {
			if (specialTextAlignStyleAttributeName == null) {
				if (! style.isEmpty()) {
					style.append(';');
				}
				if ((rightPaddingIfNecessary != null) && (textAlign == HorizontalAlignment.right)) {
					style.append("padding-right:").append(rightPaddingIfNecessary).append(';');
				}
				style.append("text-align:").append(textAlign.toTextAlignmentString());
			}
			else {
				StringBuilder textAlignStyle = new StringBuilder(32);
				if ((rightPaddingIfNecessary != null) && (textAlign == HorizontalAlignment.right)) {
					textAlignStyle.append("padding-right:").append(rightPaddingIfNecessary).append(';');
				}
				textAlignStyle.append("text-align:").append(textAlign.toTextAlignmentString());
				component.setValueExpression(specialTextAlignStyleAttributeName, ef.createValueExpression(textAlignStyle, String.class));
			}
		}
		component.setValueExpression("style", ef.createValueExpression(style.toString(), String.class));
	}

	/**
	 * Creates a value expression from a bean-relative fragment.
	 *
	 * @param fragment the binding fragment
	 * @param map whether map-style access should be used
	 * @param extraELConditionToAnd optional trailing EL condition to AND
	 * @param typeReturned the expected expression return type
	 * @param escape whether text should be escaped
	 * @param sanitise sanitisation mode
	 * @return the created value expression
	 */
	protected @Nonnull ValueExpression createValueExpressionFromFragment(@Nonnull String fragment, 
																			boolean map,
																			@Nullable String extraELConditionToAnd, 
																			@Nonnull Class<?> typeReturned,
																			boolean escape,
																			@Nullable Sanitisation sanitise) {
		return createValueExpressionFromFragment(managedBeanName + ".currentBean",
													false,
													fragment, 
													map, 
													extraELConditionToAnd,
													typeReturned,
													escape,
													sanitise);
	}

	/**
	 * Creates a value expression from a fully-qualified expression prefix and fragment.
	 *
	 * @param expressionPrefix the expression prefix
	 * @param dataWidgetVar whether the prefix is a data-widget variable
	 * @param fragment the binding or condition fragment
	 * @param map whether map-style access should be used
	 * @param extraELConditionToAnd optional trailing EL condition to AND
	 * @param typeReturned the expected expression return type
	 * @param escape whether text should be escaped
	 * @param sanitise sanitisation mode
	 * @return the created value expression
	 */
	@SuppressWarnings("java:S107") // Long parameter list preserves the existing framework/API contract.
	protected @Nonnull ValueExpression createValueExpressionFromFragment(@Nullable String expressionPrefix, 
																			boolean dataWidgetVar,
																			@Nonnull String fragment, 
																			boolean map,
																			@Nullable String extraELConditionToAnd, 
																			@Nonnull Class<?> typeReturned,
																			boolean escape,
																			@Nullable Sanitisation sanitise) {
		// default sanitisation is relaxed, for widgets that have no sanitisation set
		Sanitisation finalSanitise = (sanitise == null) ? Sanitisation.relaxed : sanitise;
		boolean escapeOrSanitise = escape || (! Sanitisation.none.equals(finalSanitise));
		StringBuilder sb = new StringBuilder(64);
		sb.append("#{");
		if (expressionPrefix != null) {
			sb.append(dataWidgetVar ? BindUtil.sanitiseBinding(expressionPrefix) : expressionPrefix);
			sb.append(escapeOrSanitise ? ".get('" : (map ? "['" : "."));
		}
		sb.append(fragment);
		if (expressionPrefix != null) {
			if (escapeOrSanitise) {
				sb.append("',").append(escape).append(",'").append(finalSanitise).append("')");
			}
			else if (map) {
				sb.append("']");
			}
		}
		if (extraELConditionToAnd != null) {
			sb.append(" and ").append(extraELConditionToAnd);
		}
		sb.append('}');

		return ef.createValueExpression(elc, sb.toString(), typeReturned);
	}

	/**
	 * Creates a boolean value expression from a Skyve condition expression.
	 *
	 * @param condition the source condition
	 * @param extraELConditionToAnd optional trailing EL condition to AND
	 * @return the created value expression
	 */
	protected @Nonnull ValueExpression createValueExpressionFromCondition(@Nonnull String condition, @Nullable String extraELConditionToAnd) {
		if (String.valueOf(false).equals(condition)) {
			return ef.createValueExpression(condition, Boolean.class);
		}
		else if (String.valueOf(true).equals(condition)) {
			if (extraELConditionToAnd == null) {
				return ef.createValueExpression(condition, Boolean.class);
			}

			return createValueExpressionFromFragment(null, false, extraELConditionToAnd, false, null, Boolean.class, false, Sanitisation.none);
		}
		else if (isInlineCondition(condition)) {
			return createValueExpressionFromFragment(null,
														false,
														createConditionFragment(managedBeanName + ".currentBean", condition),
														false,
														extraELConditionToAnd,
														Boolean.class,
														false,
														Sanitisation.none);
		}

		return createValueExpressionFromFragment(condition, true, extraELConditionToAnd, Boolean.class, false, Sanitisation.none);
	}

	/**
	 * Tests whether a condition is an inline condition expression or the inverse of one,
	 * as opposed to a condition name or a boolean literal.
	 *
	 * @param condition the condition held by view metadata; may be {@code null}
	 * @return {@code true} when the condition must be evaluated as an expression
	 */
	protected static boolean isInlineCondition(@Nullable String condition) {
		return (condition != null) &&
				(BindUtil.isSkyveExpression(condition) || BindUtil.isNegatedSkyveExpression(condition));
	}

	/**
	 * Builds the EL fragment (without <code>#{}</code>) that evaluates a condition against a bean adapter.
	 *
	 * <p>A condition name is looked up on the adapter as a map key, as it always has been.
	 * An inline condition expression cannot be, because the adapter treats a key containing
	 * braces as a message to format, so it is passed to the adapter's condition evaluation method
	 * as an EL string literal instead.
	 *
	 * @param beanExpression the EL expression that resolves to the bean adapter
	 * @param condition a condition name, an inline condition expression or its inverse; not a boolean literal
	 * @return the EL fragment
	 */
	protected static @Nonnull String createConditionFragment(@Nonnull String beanExpression, @Nonnull String condition) {
		StringBuilder result = new StringBuilder(beanExpression.length() + condition.length() + 24);
		result.append(beanExpression);
		if (isInlineCondition(condition)) {
			// escape for an EL string literal
			result.append(".evaluateCondition('").append(condition.replace("\\", "\\\\").replace("'", "\\'")).append("')");
		}
		else {
			result.append("['").append(condition).append("']");
		}
		return result.toString();
	}
	
	/**
	 * Builds an OR expression fragment from multiple conditions.
	 *
	 * @param conditions the conditions to join with OR
	 * @return the OR expression fragment
	 */
	protected @Nonnull String createOredValueExpressionFragmentFromConditions(@Nullable String[] conditions) {
		StringBuilder result = new StringBuilder(64);
		
		if ((conditions != null) && (conditions.length > 0)) {
			for (String condition : conditions) {
				if (String.valueOf(true).equals(condition) || String.valueOf(false).equals(condition)) {
					result.append(condition);
				}
				else {
					result.append(createConditionFragment(managedBeanName + ".currentBean", condition));
				}
				result.append(" or ");
			}
			result.setLength(result.length() - 4); // remove last or
		}
		
		return result.toString();
	}
	
	/**
	 * Creates an OR-combined boolean value expression from multiple conditions.
	 *
	 * @param conditions the conditions to combine
	 * @return the combined value expression, or {@code null} when no conditions exist
	 */
	protected @Nullable ValueExpression createOredValueExpressionFromConditions(@Nullable String[] conditions) {
		if (conditions == null) {
			return null;
		}
		if (conditions.length == 1) {
			return createValueExpressionFromCondition(conditions[0], null);
		}
		if (conditions.length > 0) {
			return createValueExpressionFromFragment(null, 
														false, 
														createOredValueExpressionFragmentFromConditions(conditions), 
														false, 
														null, 
														Boolean.class,
														false,
														Sanitisation.none);
		}
		return null;
	}
	
	/**
	 * Creates a panel group configured for wrap, alignment, visibility, and layout.
	 *
	 * @param nowrap whether white-space should be nowrap
	 * @param middle whether vertical middle alignment is applied
	 * @param blockLayout whether block layout is used
	 * @param invisibleCondition optional invisible condition
	 * @param widgetId optional widget ID
	 * @return the configured panel group
	 */
	protected @Nonnull HtmlPanelGroup panelGroup(boolean nowrap, 
													boolean middle, 
													boolean blockLayout,
													@Nullable String invisibleCondition,
													@Nullable String widgetId) {
		HtmlPanelGroup result = (HtmlPanelGroup) a.createComponent(HtmlPanelGroup.COMPONENT_TYPE);
		StringBuilder style = new StringBuilder(32);
		if (nowrap) {
			style.append("white-space:nowrap;");
		}
		if (middle) {
			style.append("vertical-align:middle;");
		}
		if (! style.isEmpty()) {
			result.setStyle(style.toString());
		}
		setInvisible(result, invisibleCondition, null);
		setId(result, widgetId);
		if (blockLayout) {
			result.setLayout("block");
		}
		return result;
	}
	
	/**
	 * Creates a PrimeFaces column configured for visibility, size, and spanning.
	 *
	 * @param invisible invisible condition
	 * @param noWrap whether content should be nowrap
	 * @param top whether top vertical alignment should be applied
	 * @param pixelWidth fixed width in pixels
	 * @param responsiveWidth responsive width unit
	 * @param percentageWidth width in percent
	 * @param colspan column span
	 * @param rowspan row span
	 * @return the configured column
	 */
	@SuppressWarnings("java:S107") // Long parameter list preserves the existing framework/API contract.
	protected @Nonnull Column column(@Nullable String invisible, 
										boolean noWrap, 
										boolean top, 
										@Nullable Integer pixelWidth, 
										@Nullable Integer responsiveWidth,
										@Nullable Integer percentageWidth,
										int colspan, 
										int rowspan) {
		Column result = (Column) a.createComponent(Column.COMPONENT_TYPE);
		setInvisible(result, invisible, null);
		setId(result, null);
		if (colspan > 1) {
			result.setColspan(colspan);
		}
		if (rowspan > 1) {
			result.setRowspan(rowspan);
		}

		String existingStyle = noWrap ? 
								(top ? "white-space:nowrap;vertical-align:top !important;" : "white-space:nowrap;") :
								(top ? "vertical-align:top !important;" : null);
		setSizeAndTextAlignStyle(result, existingStyle, pixelWidth, responsiveWidth, percentageWidth, null, null, null);

		return result;
	}
	
	/**
	 * Creates a PrimeFaces message component for a target input component.
	 *
	 * <p>The message text must already be normalised for the PF message channel.
	 * Skyve renders PF messages as HTML-capable output to match global
	 * {@code p:messages} and {@code p:growl} usage.
	 *
	 * @param forId the target component ID
	 * @return the configured message component
	 */
	protected @Nonnull Message message(@Nonnull String forId) {
		return message(forId, true);
	}

	/**
	 * Creates a PrimeFaces message component.
	 *
	 * <p>Side effects: asks the JSF application to create a detached PrimeFaces
	 * message component. The required-message text assigned to the target input is
	 * already normalised for unescaped PF message output.
	 *
	 * @param forId the target component ID
	 * @param escapeRequiredMessage retained for layout API compatibility; callers
	 *        must normalise message text before component creation
	 * @return the configured message component
	 */
	protected @Nonnull Message message(@Nonnull String forId, boolean escapeRequiredMessage) {
		Message message = (Message) a.createComponent(Message.COMPONENT_TYPE);
		setId(message, null);
		message.setFor(forId);
		message.setShowDetail(true);
		message.setShowSummary(false);
		message.setDisplay("icon");
		message.setEscape(false);

		return message;
	}
}
