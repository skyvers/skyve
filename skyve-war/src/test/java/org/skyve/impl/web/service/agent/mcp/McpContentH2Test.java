package org.skyve.impl.web.service.agent.mcp;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assertions.fail;
import static org.skyve.impl.web.service.agent.mcp.McpClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.mcp.McpClient.error;
import static org.skyve.impl.web.service.agent.mcp.McpClient.issue;
import static org.skyve.impl.web.service.agent.mcp.McpClient.list;
import static org.skyve.impl.web.service.agent.mcp.McpClient.result;
import static org.skyve.impl.web.service.agent.mcp.McpClient.user;

import java.awt.image.BufferedImage;
import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.util.Base64;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Random;
import java.util.Set;

import javax.imageio.ImageIO;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.agent.AgentPrincipal;
import org.skyve.agent.AgentScope;
import org.skyve.impl.agent.AgentTokens;
import org.skyve.impl.content.AbstractContentManager;
import org.skyve.impl.content.FileSystemContentManager;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.service.agent.AgentSchemas;
import org.skyve.metadata.user.User;
import org.skyve.util.JSON;
import org.springframework.mock.web.DelegatingServletInputStream;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.mock.web.MockHttpServletResponse;

import jakarta.servlet.ServletInputStream;
import jakarta.servlet.http.HttpServletResponse;
import modules.admin.domain.Contact;
import modules.kitchensink.domain.UploadFixture;
import util.AbstractH2TestTruncate;

/**
 * Moves files through the real {@link McpServlet}, as an MCP client would: a receipt photo of more than 64 KiB
 * attached to a contact's image with a {@code write} token, saved, observed and downloaded as an image block with the
 * same bytes; a PDF downloaded as an embedded resource, as is a file that claims to be an image but is not, and a text
 * file as the resource's text; each result checked against the output schema that
 * {@code tools/list} gave. And the body's limits, read only after the token: a body over 64 KiB from a {@code read}
 * token, or from a caller with no good token, refused without the server reading it, as a stream that counts what was
 * read shows; and a {@code write} token's larger limit.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class McpContentH2Test extends AbstractH2TestTruncate {
	private static final String DEV = "kitchensink.dev";
	private static final String CONTACT_MANAGER = "admin.ContactManager";
	private static final int KIB = 1024;

	private User superUser;
	private boolean addedAgentRole;
	private String serverUrl;
	private boolean accessControl;
	private Class<? extends AbstractContentManager> contentManager;
	private boolean fileStorage;
	private int contentLimit;
	/** Each tool's output schema, as a write token's {@code tools/list} answered it. */
	private Map<String, Map<String, Object>> outputSchemas;

	@BeforeEach
	void contentStore() {
		superUser = CORE.getPersistence().getUser();
		addedAgentRole = ((CustomerImpl) superUser.getCustomer()).getAgentRoles().add(AGENT_USER);
		serverUrl = UtilImpl.SERVER_URL;
		UtilImpl.SERVER_URL = McpClient.SERVER_URL;
		accessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		contentManager = AbstractContentManager.IMPLEMENTATION_CLASS;
		fileStorage = UtilImpl.CONTENT_FILE_STORAGE;
		contentLimit = UtilImpl.UPLOADS_CONTENT_MAXIMUM_SIZE_IN_MB;
		AbstractContentManager.IMPLEMENTATION_CLASS = FileSystemContentManager.class;
		UtilImpl.CONTENT_FILE_STORAGE = true;
	}

	@AfterEach
	void restore() {
		AbstractPersistence.get().setUser(superUser);
		if (addedAgentRole) {
			((CustomerImpl) superUser.getCustomer()).getAgentRoles().remove(AGENT_USER);
		}
		UtilImpl.SERVER_URL = serverUrl;
		UtilImpl.ACCESS_CONTROL = accessControl;
		AbstractContentManager.IMPLEMENTATION_CLASS = contentManager;
		UtilImpl.CONTENT_FILE_STORAGE = fileStorage;
		UtilImpl.UPLOADS_CONTENT_MAXIMUM_SIZE_IN_MB = contentLimit;
	}

	/**
	 * A receipt photo, a PNG of more than 64 KiB, is attached to a new contact's image over MCP with a write token, the
	 * contact saved and observed with the photo's name, type and size, and the photo downloaded as an image block with
	 * the same bytes; the structured content of each answer matches its tool's output schema, and never holds the
	 * bytes.
	 */
	@Test
	void aReceiptPhotoIsAttachedSavedObservedAndDownloadedAsAnImage() throws Exception {
		McpClient client = writer("receiptAgent", CONTACT_MANAGER);
		byte[] photo = photo();
		String conversation = c(structured("open", result(client.post(client.call("open", Map.of("module", "admin", "document", Contact.DOCUMENT_NAME))))));
		String named = c(call(client, "set", args(conversation, "binding", Contact.namePropertyName, "value", "Receipt Holder")));

		MockHttpServletRequest attach = client.call("attach", args(named, "binding", Contact.imagePropertyName, "fileName", "receipt.png",
																		"contentType", "image/png", "base64", Base64.getEncoder().encodeToString(photo)));
		int bodyLength = attach.getContentLength();
		String attached = c(structured("attach", result(client.post(attach))));
		Map<String, Object> saved = call(client, "save", args(attached));
		Map<String, Object> downloadResult = result(client.post(client.call("download", args(c(saved), "binding", Contact.imagePropertyName))));
		Map<String, Object> downloaded = structured("download", downloadResult);
		List<Map<String, Object>> content = list(downloadResult, "content");
		Map<String, Object> image = content.get(1);

		Map<String, Object> file = Map.of("fileName", "receipt.png", "contentType", "image/png", "size", Long.valueOf(photo.length));
		assertAll(() -> assertTrue(bodyLength > 64 * KIB, "a body over 64 KiB: " + bodyLength),
					() -> assertEquals(Boolean.TRUE, saved.get("persisted")),
					() -> assertEquals(file, value(saved, Contact.imagePropertyName), "the saved contact's image"),
					() -> assertEquals(Map.of("binding", Contact.imagePropertyName, "fileName", "receipt.png", "contentType", "image/png",
												"size", Long.valueOf(photo.length)),
										downloaded),
					() -> assertEquals(2, content.size(), "the text copy, then the image"),
					() -> assertEquals(Set.of("type", "data", "mimeType"), image.keySet()),
					() -> assertEquals("image", image.get("type")),
					() -> assertEquals("image/png", image.get("mimeType")),
					() -> assertArrayEquals(photo, Base64.getDecoder().decode((String) image.get("data")), "the same bytes"));
	}

	/**
	 * A file that is not an image is downloaded as an embedded resource, its bytes the resource's blob, under a
	 * {@code skyve:content} URI naming the field and the file.
	 */
	@Test
	void aFileThatIsNotAnImageIsDownloadedAsAnEmbeddedResource() throws Exception {
		McpClient client = writer("pdfAgent", DEV);
		byte[] pdf = new byte[3 * KIB];
		new Random(3).nextBytes(pdf);
		String conversation = c(structured("open", result(client.post(client.call("open", Map.of("module", "kitchensink", "document", UploadFixture.DOCUMENT_NAME))))));
		String attached = c(call(client, "attach", args(conversation, "binding", UploadFixture.contentLinkNonePropertyName, "fileName", "receipt copy.pdf",
															"contentType", "application/pdf", "base64", Base64.getEncoder().encodeToString(pdf))));

		Map<String, Object> result = result(client.post(client.call("download", args(attached, "binding", UploadFixture.contentLinkNonePropertyName))));
		structured("download", result);
		Map<String, Object> block = list(result, "content").get(1);
		@SuppressWarnings("unchecked")
		Map<String, Object> resource = (Map<String, Object>) Objects.requireNonNull(block.get("resource"), block.toString());

		assertAll(() -> assertEquals("resource", block.get("type")),
					() -> assertEquals("skyve:content/contentLinkNone/receipt%20copy.pdf", resource.get("uri")),
					() -> assertEquals("application/pdf", resource.get("mimeType")),
					() -> assertArrayEquals(pdf, Base64.getDecoder().decode((String) resource.get("blob")), "the same bytes"));
	}

	/**
	 * A file whose type claims an image its bytes are not goes back as an embedded resource with its bytes, not as an
	 * image block a model would refuse; a text file and a JSON file in UTF-8 go back as the resource's text, so that a
	 * client shows a model the words; a text file that is not valid UTF-8 goes back as its bytes.
	 */
	@Test
	void mislabelledImagesAndTextFilesAreDownloadedAsResources() throws Exception {
		McpClient client = writer("textAgent", DEV);
		String conversation = c(structured("open", result(client.post(client.call("open", Map.of("module", "kitchensink", "document", UploadFixture.DOCUMENT_NAME))))));
		byte[] notAPng = "not a picture".getBytes(StandardCharsets.UTF_8);
		String words = "h\u00e9llo, w\u00f6rld\n";
		byte[] latin = "caf\u00e9".getBytes(StandardCharsets.ISO_8859_1);

		Map<String, Object> mislabelled = downloaded(client, conversation, "fake.png", "image/png", notAPng);
		Map<String, Object> note = downloaded(client, conversation, "note.txt", "text/plain; charset=UTF-8", words.getBytes(StandardCharsets.UTF_8));
		Map<String, Object> json = downloaded(client, conversation, "data.json", "application/json", "{\"a\":1}".getBytes(StandardCharsets.UTF_8));
		Map<String, Object> notUtf8 = downloaded(client, conversation, "latin.txt", "text/plain", latin);

		assertAll(() -> assertEquals("image/png", mislabelled.get("mimeType")),
					() -> assertArrayEquals(notAPng, Base64.getDecoder().decode((String) mislabelled.get("blob")), "the same bytes"),
					() -> assertEquals(Set.of("uri", "mimeType", "text"), note.keySet()),
					() -> assertEquals("text/plain", note.get("mimeType")),
					() -> assertEquals(words, note.get("text")),
					() -> assertEquals("{\"a\":1}", json.get("text")),
					() -> assertEquals(Set.of("uri", "mimeType", "blob"), notUtf8.keySet()),
					() -> assertArrayEquals(latin, Base64.getDecoder().decode((String) notUtf8.get("blob")), "the same bytes"));
	}

	/**
	 * A read token's body over 64 KiB is refused 400 as it always was, without the server reading a byte of it when its
	 * length is declared, and after one byte over the limit when it is not; a caller with no token, or a bad one, is
	 * refused 401 without the server reading its body at all.
	 */
	@Test
	void aBodyOver64KiBIsRefusedWithoutBeingReadUnlessTheTokenMayWrite() throws Exception {
		McpClient reader = new McpClient(superUser).token(issue(user("readerAgent", AGENT_USER, DEV)));
		McpClient anonymous = new McpClient(superUser);
		McpClient guesser = new McpClient(superUser).token("skyve_not-a-token");
		byte[] body = padded(100 * KIB);
		int[] declared = new int[1];
		int[] chunked = new int[1];
		int[] unauthenticated = new int[1];
		int[] guessed = new int[1];

		MockHttpServletResponse refused = reader.post(counted(reader, body, true, declared));
		MockHttpServletResponse refusedChunked = reader.post(counted(reader, body, false, chunked));
		MockHttpServletResponse noToken = anonymous.post(counted(anonymous, body, true, unauthenticated));
		MockHttpServletResponse badToken = guesser.post(counted(guesser, body, false, guessed));

		Map<String, Object> error = error(refused, HttpServletResponse.SC_BAD_REQUEST, McpError.INVALID_REQUEST);
		assertAll(() -> assertEquals("The request is larger than 65536 bytes", error.get("message")),
					() -> assertFalse(McpClient.body(refused).containsKey("id"), "the body was not read for its id"),
					() -> assertEquals(0, declared[0], "a declared length over the limit: nothing read"),
					() -> assertEquals(HttpServletResponse.SC_BAD_REQUEST, refusedChunked.getStatus()),
					() -> assertEquals(64 * KIB + 1, chunked[0], "no declared length: one byte over the limit read"),
					() -> assertEquals(HttpServletResponse.SC_UNAUTHORIZED, noToken.getStatus()),
					() -> assertEquals(0, unauthenticated[0], "no token: nothing read"),
					() -> assertEquals(HttpServletResponse.SC_UNAUTHORIZED, badToken.getStatus()),
					() -> assertEquals(0, guessed[0], "a bad token: nothing read"));
	}

	/**
	 * A write token's limit is the content upload limit in base64, a sixteenth more for escaped slashes, and 64 KiB for
	 * the rest: 14,920,365 bytes at the default of 10 MB. A body over it is refused without being read, and a read
	 * token's limit stays 64 KiB.
	 */
	@Test
	void aWriteTokensLimitFitsAFileAtTheContentUploadLimit() throws Exception {
		McpClient client = writer("limitAgent", DEV);
		User agent = CORE.getPersistence().getUser();
		AgentPrincipal write = new AgentPrincipal(agent, "key", "agent", Set.of(AgentScope.read, AgentScope.write));
		AgentPrincipal read = new AgentPrincipal(agent, "key", "agent", Set.of(AgentScope.read));
		int defaultLimit = McpServlet.bodyLimit(write);
		UtilImpl.UPLOADS_CONTENT_MAXIMUM_SIZE_IN_MB = 1;
		int oneMegabyte = McpServlet.bodyLimit(write);
		int[] read1 = new int[1];

		MockHttpServletResponse refused = client.post(counted(client, padded(oneMegabyte + 1), true, read1));

		Map<String, Object> error = error(refused, HttpServletResponse.SC_BAD_REQUEST, McpError.INVALID_REQUEST);
		assertAll(() -> assertEquals(14_920_365, defaultLimit),
					() -> assertEquals(65_536 + 1_398_104 + 87_381, oneMegabyte),
					() -> assertEquals(McpServlet.MAXIMUM_BODY_BYTES, McpServlet.bodyLimit(read)),
					() -> assertEquals("The request is larger than " + oneMegabyte + " bytes", error.get("message")),
					() -> assertEquals(0, read1[0], "nothing read"));
	}

	/**
	 * Makes a client with a write token of a new user with the agent role and another, and reads its tools' output
	 * schemas.
	 */
	private McpClient writer(String userName, String role) throws Exception {
		McpClient result = new McpClient(superUser).token(issue(user(userName, AGENT_USER, role), AgentTokens.WRITE_SCOPE));
		outputSchemas = new LinkedHashMap<>();
		for (Map<String, Object> tool : list(result(result.post(result.modern("tools/list", Map.of()))), "tools")) {
			@SuppressWarnings("unchecked")
			Map<String, Object> schema = (Map<String, Object>) tool.get("outputSchema");
			outputSchemas.put((String) tool.get("name"), schema);
		}
		return result;
	}

	/**
	 * Calls a tool and returns its structured content, checked.
	 */
	private Map<String, Object> call(McpClient client, String tool, Map<String, Object> arguments) throws Exception {
		return structured(tool, result(client.post(client.call(tool, arguments))));
	}

	/**
	 * Asserts a tool result is not an error, that its structured content matches the tool's output schema and its
	 * first block is its text copy, and returns it.
	 */
	@SuppressWarnings("unchecked")
	private Map<String, Object> structured(String tool, Map<String, Object> result) throws Exception {
		assertEquals(Boolean.FALSE, result.get("isError"), result.toString());
		Map<String, Object> structured = (Map<String, Object>) Objects.requireNonNull(result.get("structuredContent"), result.toString());
		AgentSchemas.assertValid(structured, Objects.requireNonNull(outputSchemas.get(tool), tool), tool);
		assertEquals(structured, JSON.unmarshall((String) list(result, "content").get(0).get("text"), Map.class), "the text block");
		return structured;
	}

	/**
	 * Attaches a file to the upload fixture's link field over MCP, downloads it, and returns the embedded resource
	 * its second block must be.
	 */
	@SuppressWarnings("unchecked")
	private Map<String, Object> downloaded(McpClient client, String conversation, String fileName, String contentType, byte[] bytes) throws Exception {
		String binding = UploadFixture.contentLinkNonePropertyName;
		String attached = c(call(client, "attach", args(conversation, "binding", binding, "fileName", fileName, "contentType", contentType,
															"base64", Base64.getEncoder().encodeToString(bytes))));
		Map<String, Object> result = result(client.post(client.call("download", args(attached, "binding", binding))));
		structured("download", result);
		Map<String, Object> block = list(result, "content").get(1);
		assertEquals("resource", block.get("type"), block.toString());
		return (Map<String, Object>) Objects.requireNonNull(block.get("resource"), block.toString());
	}

	/**
	 * Builds a request whose body counts the bytes the server reads, declaring its length or not.
	 */
	private static MockHttpServletRequest counted(McpClient client, byte[] body, boolean declared, int[] read) {
		MockHttpServletRequest base = client.request("{}");
		MockHttpServletRequest result = new MockHttpServletRequest("POST", "/mcp") {
			@Override
			@SuppressWarnings("resource") // the servlet closes the request's stream, which wraps only an array
			public ServletInputStream getInputStream() {
				return new DelegatingServletInputStream(new InputStream() {
					private final ByteArrayInputStream in = new ByteArrayInputStream(body);

					@Override
					public int read() {
						int b = in.read();
						if (b >= 0) {
							read[0]++;
						}
						return b;
					}
				});
			}

			@Override
			public long getContentLengthLong() {
				return declared ? body.length : -1L;
			}

			@Override
			public int getContentLength() {
				return declared ? body.length : -1;
			}
		};
		result.setRemoteAddr(base.getRemoteAddr());
		result.setContentType("application/json");
		String authorization = base.getHeader("Authorization");
		if (authorization != null) {
			result.addHeader("Authorization", authorization);
		}
		return result;
	}

	/**
	 * Makes a JSON-RPC ping padded to a length.
	 */
	private static byte[] padded(int length) {
		String start = "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"ping\",\"params\":{\"pad\":\"";
		String end = "\"}}";
		return (start + "x".repeat(length - start.length() - end.length()) + end).getBytes(StandardCharsets.UTF_8);
	}

	/**
	 * Draws a noisy PNG of more than 64 KiB, as a photo of a receipt is.
	 */
	private static byte[] photo() throws IOException {
		BufferedImage image = new BufferedImage(200, 200, BufferedImage.TYPE_INT_RGB);
		Random random = new Random(200);
		for (int x = 0; x < 200; x++) {
			for (int y = 0; y < 200; y++) {
				image.setRGB(x, y, random.nextInt(0x1000000));
			}
		}
		ByteArrayOutputStream result = new ByteArrayOutputStream();
		assertTrue(ImageIO.write(image, "png", result));
		byte[] bytes = result.toByteArray();
		assertTrue(bytes.length > 64 * KIB, "a photo over 64 KiB: " + bytes.length);
		return bytes;
	}

	/**
	 * Builds the arguments of a call on a conversation, with name and value pairs.
	 */
	private static Map<String, Object> args(String c, Object... nameValues) {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put("c", c);
		for (int i = 0; i < nameValues.length; i += 2) {
			result.put((String) nameValues[i], nameValues[i + 1]);
		}
		return result;
	}

	/**
	 * Returns an observation's conversation.
	 */
	private static String c(Map<String, Object> observation) {
		return (String) Objects.requireNonNull(observation.get("c"), observation.toString());
	}

	/**
	 * Returns an observed field's value; the field must be shown.
	 */
	@SuppressWarnings("unchecked")
	private static Object value(Map<String, Object> observation, String binding) {
		for (Map<String, Object> field : (List<Map<String, Object>>) observation.get("fields")) {
			if (binding.equals(field.get("binding"))) {
				return field.get("value");
			}
		}
		return fail(binding + " in " + observation);
	}
}
