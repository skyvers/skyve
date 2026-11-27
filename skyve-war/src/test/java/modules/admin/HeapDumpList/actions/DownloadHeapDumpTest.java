package modules.admin.HeapDumpList.actions;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;

import org.junit.jupiter.api.Test;
import org.skyve.domain.messages.ValidationException;

import modules.admin.domain.HeapDumpList;
import util.AbstractH2Test;

@SuppressWarnings("static-method")
class DownloadHeapDumpTest extends AbstractH2Test {

	/** The message is markup, so the selected name, which the request sent, is escaped in it. */
	@SuppressWarnings("null") // passes null on purpose
	@Test
	void theMissingNameIsEscapedInTheMessage() {
		DownloadHeapDump action = new DownloadHeapDump();
		HeapDumpList bean = new HeapDumpList();
		bean.setSelectedName("<b>gone</b>.hprof");
		ValidationException e = assertThrows(ValidationException.class, () -> action.prepare(bean, null));
		assertEquals("heap dump &lt;b&gt;gone&lt;/b&gt;.hprof no longer exists", e.getMessages().get(0).getText());
	}

	@SuppressWarnings("null") // passes null on purpose
	@Test
	void prepareWithNonExistentFileThrowsValidationException() {
		DownloadHeapDump action = new DownloadHeapDump();
		HeapDumpList bean = new HeapDumpList();
		bean.setSelectedName("nonexistent_heap_dump_that_does_not_exist.hprof");
		// file doesn't exist → throws ValidationException
		assertThrows(ValidationException.class, () -> action.prepare(bean, null));
	}
}
