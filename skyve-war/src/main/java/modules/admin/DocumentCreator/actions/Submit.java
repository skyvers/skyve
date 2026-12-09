package modules.admin.DocumentCreator.actions;

import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.MessageSeverity;
import org.skyve.domain.messages.ValidationException;
import org.skyve.impl.metadata.repository.document.DocumentMetaData;
import org.skyve.impl.metadata.repository.module.ModuleMetaData;
import org.skyve.impl.script.SkyveScriptInterpreter;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.controller.AgentPolicy;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.web.WebContext;

import jakarta.annotation.Nonnull;
import modules.admin.domain.DocumentCreator;

/**
 * Executes script submission for document metadata generation.
 * <p>
 * The action validates required inputs, runs the script interpreter, writes
 * generated module/document metadata to disk, and reports outcomes to the UI.
 */
public class Submit implements ServerSideAction<DocumentCreator> {
	/**
	 * Validates the submission and writes generated metadata output.
	 *
	 * @param bean
	 *        the script submission bean
	 * @param webContext
	 *        the current web context used for growl notifications
	 * @return a result wrapping {@code bean}
	 * @throws Exception
	 *         if validation fails or metadata generation cannot complete
	 */
	@Override
	public ServerSideActionResult<DocumentCreator> execute(DocumentCreator bean, WebContext webContext) throws Exception {

		if (bean.getOutputLocation() == null) {
			throw new ValidationException(new Message(DocumentCreator.outputLocationPropertyName, "Output location is required"));
		}

		parseScript(bean, webContext);

		return new ServerSideActionResult<>(bean);
	}

	/**
	 * Parses and processes the script, then persists generated module/document XML.
	 *
	 * @param bean
	 *        the script source and output configuration
	 * @param webContext
	 *        the current web context for user feedback
	 */
	@SuppressWarnings("boxing")
	private static void parseScript(DocumentCreator bean, WebContext webContext) {
		SkyveScriptInterpreter i = new SkyveScriptInterpreter(bean.getScript(), bean.getDefaultModule());
		i.preProcess();
		i.process();

		if (i.getModules().size() > 0) {
			String sourceDirectory = bean.getOutputLocation();

			for(ModuleMetaData m : i.getModules()) {
				XMLMetaData.marshalModule(m, false, sourceDirectory);
				final String moduleDirectory = String.format("%s/%s/", sourceDirectory, m.getName());
						
				if (i.getDocuments().size() > 0) {
					for (DocumentMetaData d : i.getDocuments()) {
						XMLMetaData.marshalDocument(d, false, moduleDirectory);
					}
				}
			}

			webContext.growl(MessageSeverity.info, String.format("Wrote %d modules and %d documents to %s",
					i.getModules().size(),
					i.getDocuments().size(),
					bean.getOutputLocation()));
		} else {
			throw new ValidationException(new Message(DocumentCreator.defaultModulePropertyName,
					"No module was specified in the script, a default module is required."));
		}
	}

	/**
	 * Returns {@link AgentPolicy#never}: no agent may run this action, whoever confirms it; only a person can, in Skyve.
	 */
	@Override
	public @Nonnull AgentPolicy getAgentPolicy() {
		return AgentPolicy.never;
	}
}
