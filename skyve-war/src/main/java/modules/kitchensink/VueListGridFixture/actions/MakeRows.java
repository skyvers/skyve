package modules.kitchensink.VueListGridFixture.actions;

import java.awt.Color;
import java.awt.image.BufferedImage;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.math.BigDecimal;
import java.time.LocalDate;

import javax.imageio.ImageIO;

import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.content.AttachmentContent;
import org.skyve.content.ContentManager;
import org.skyve.content.MimeType;
import org.skyve.domain.messages.ValidationException;
import org.skyve.domain.types.DateOnly;
import org.skyve.domain.types.Decimal2;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.persistence.Persistence;
import org.skyve.web.WebContext;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import modules.kitchensink.domain.KitchensinkDocument;
import modules.kitchensink.domain.ListAttributes;
import modules.kitchensink.domain.ListAttributes.ConstantEnum;
import modules.kitchensink.domain.VueListGridFixture;

/**
 * Makes the tagged rows that the fixture's grids list, after deleting any made before with the same tag.
 * <p>
 * Row {@code n} (from 1) is a list attributes whose Id is the tag, whose Text is the tag and {@code n} in two digits,
 * whose Normal Integer is {@code n} and Decimal 2 is {@code n * 1.25}, whose Constant Enum goes one, two, three, whose
 * Boolean Flag is set for odd rows, whose Date is the {@code n}th of January 2026 (rows past 31 start again from the
 * 1st), whose Markup is {@code <b>Bold n</b>}
 * and whose Memo is {@code Memo n}. The first row also has an image, a small red square. So a grid's summaries are
 * known: for 12 rows, Normal Integer sums to 78 and Decimal 2 to 97.50.
 */
public class MakeRows implements ServerSideAction<VueListGridFixture> {
	private static final int DEFAULT_ROW_COUNT = 12;
	private static final int MAX_ROW_COUNT = 200;
	private static final String DECIMAL2_STEP = "1.25";

	/**
	 * Makes the fixture's tagged rows.
	 *
	 * @param bean	the fixture, whose tag and row count say what to make
	 * @param webContext	the current web context
	 * @return	the fixture, with an outcome saying how many rows it made
	 * @throws ValidationException	if the fixture has no tag, or a row count outside 1 to 200
	 * @throws Exception	if a row or its image cannot be saved
	 */
	@Override
	public ServerSideActionResult<VueListGridFixture> execute(VueListGridFixture bean, WebContext webContext)
	throws Exception {
		String tag = DeleteRows.tag(bean);
		Integer rowCount = bean.getRowCount();
		int count = (rowCount == null) ? DEFAULT_ROW_COUNT : rowCount.intValue();
		if ((count < 1) || (count > MAX_ROW_COUNT)) {
			throw new ValidationException(VueListGridFixture.rowCountPropertyName,
											"Make between 1 and " + MAX_ROW_COUNT + " rows");
		}

		DeleteRows.deleteRows(tag);
		Persistence persistence = CORE.getPersistence();
		ConstantEnum[] enums = ConstantEnum.values();
		for (int n = 1; n <= count; n++) {
			ListAttributes row = ListAttributes.newInstance();
			row.setId(tag);
			row.setText(String.format("%s %02d", tag, Integer.valueOf(n)));
			row.setNormalInteger(Integer.valueOf(n));
			row.setDecimal2(new Decimal2(new BigDecimal(DECIMAL2_STEP).multiply(BigDecimal.valueOf(n))));
			row.setConstantEnum(enums[(n - 1) % enums.length]);
			row.setBooleanFlag(Boolean.valueOf((n % 2) == 1));
			row.setDate(new DateOnly(LocalDate.of(2026, 1, ((n - 1) % 31) + 1)));
			row.setMarkup("<b>Bold " + n + "</b>");
			row.setMemo("Memo " + n);
			if (n == 1) {
				row.setImage(putImage(row));
			}
			persistence.save(row);
		}
		bean.setOutcome("Made " + count + " rows");
		return new ServerSideActionResult<>(bean);
	}

	/**
	 * Puts a small red square in the content repository as the row's image.
	 *
	 * @return	the image's content id, which the content manager gives it (none from a no-op content manager)
	 */
	private static @Nullable String putImage(@Nonnull ListAttributes row) throws Exception {
		AttachmentContent image = new AttachmentContent(row.getBizCustomer(),
															KitchensinkDocument.LIST_ATTRIBUTES,
															row.getBizDataGroupId(),
															row.getBizUserId(),
															row.getBizId(),
															ListAttributes.imagePropertyName);
		image.attachment("red.png", MimeType.png, redSquare());
		try (ContentManager contentManager = EXT.newContentManager()) {
			contentManager.put(image, false);
		}
		return image.getContentId();
	}

	private static @Nonnull byte[] redSquare() throws IOException {
		BufferedImage square = new BufferedImage(16, 16, BufferedImage.TYPE_INT_RGB);
		for (int x = 0; x < 16; x++) {
			for (int y = 0; y < 16; y++) {
				square.setRGB(x, y, Color.RED.getRGB());
			}
		}
		ByteArrayOutputStream result = new ByteArrayOutputStream();
		ImageIO.write(square, "png", result);
		return result.toByteArray();
	}
}
