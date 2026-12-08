package modules.kitchensink.AgentFixture;

import java.math.BigDecimal;
import java.math.RoundingMode;

import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.metadata.model.document.Bizlet;
import org.skyve.web.WebContext;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import modules.kitchensink.domain.AgentFixture;
import modules.kitchensink.domain.AgentFixtureCategory;

/**
 * Works out the tax on an agent fixture's amount when the view is rerendered from it, as the Biz Hub Apps expense
 * claim does.
 */
public class AgentFixtureBizlet extends Bizlet<AgentFixture> {
	/** The tax rate used when there is no category, or the category has no tax rate: 10 percent. */
	private static final BigDecimal DEFAULT_RATE = new BigDecimal("0.1");

	/**
	 * Sets Amount Ex Tax and Amount Tax from Amount when the rerender comes from Amount. The rate is the category's
	 * tax rate, or 0.1 with no category (or none on the category); a category that is not taxable has no tax. A null
	 * Amount clears both.
	 *
	 * @param source	the binding of the widget whose event rerenders the view
	 * @param bean	the fixture
	 * @param webContext	the web context
	 * @throws Exception	if the base class's processing fails
	 */
	@Override
	public void preRerender(@Nonnull String source, @Nonnull AgentFixture bean, @Nonnull WebContext webContext)
	throws Exception {
		if (AgentFixture.amountPropertyName.equals(source)) {
			Decimal2 amount = bean.getAmount();
			if (amount == null) {
				bean.setAmountExTax(null);
				bean.setAmountTax(null);
			}
			else {
				Decimal2 exTax = exTax(amount, bean.getCategory());
				bean.setAmountExTax(exTax);
				bean.setAmountTax(amount.subtract(exTax));
			}
		}
		super.preRerender(source, bean, webContext);
	}

	/**
	 * Returns an amount without its tax.
	 *
	 * @param amount	the amount including tax
	 * @param category	the fixture's category, or null
	 * @return	the amount itself for a category that is not taxable, otherwise the amount divided by one plus the rate,
	 * 			rounded half up to 2 places
	 */
	private static @Nonnull Decimal2 exTax(@Nonnull Decimal2 amount, @Nullable AgentFixtureCategory category) {
		if ((category != null) && Boolean.FALSE.equals(category.getTaxable())) {
			return amount;
		}
		Decimal5 categoryRate = (category == null) ? null : category.getTaxRate();
		BigDecimal rate = (categoryRate == null) ? DEFAULT_RATE : categoryRate.bigDecimalValue();
		return new Decimal2(amount.bigDecimalValue().divide(BigDecimal.ONE.add(rate), 2, RoundingMode.HALF_UP));
	}
}
