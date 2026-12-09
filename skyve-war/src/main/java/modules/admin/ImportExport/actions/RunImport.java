package modules.admin.ImportExport.actions;

import java.io.File;
import java.io.FileInputStream;
import java.io.InputStream;

import org.skyve.CORE;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.MessageSeverity;
import org.skyve.domain.messages.OptimisticLockException;
import org.skyve.domain.messages.UploadException;
import org.skyve.domain.messages.ValidationException;
import org.skyve.impl.bizport.AbstractDataFileLoader.LoaderActivityType;
import org.skyve.impl.bizport.DataFileField;
import org.skyve.impl.bizport.DataFileField.LoadAction;
import org.skyve.impl.bizport.POISheetLoader;
import org.skyve.metadata.controller.AgentPolicy;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.persistence.Persistence;
import org.skyve.util.Binder;
import org.skyve.util.OWASP;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.skyve.web.WebContext;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;
import modules.admin.ImportExport.ImportExportUtil;
import modules.admin.domain.ImportExport;
import modules.admin.domain.ImportExport.RollbackErrors;
import modules.admin.domain.ImportExportColumn;

/**
 * Imports spreadsheet data into a target document using configured bindings.
 */
public class RunImport implements ServerSideAction<ImportExport> {
	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(RunImport.class);

	/**
	 * Executes the import workflow for an uploaded spreadsheet file.
	 * <p>
	 * The action validates headers, maps configured bindings, iterates data rows,
	 * saves each resolved bean, and writes user-visible import results.
	 *
	 * @param bean
	 *        the import/export configuration bean
	 * @param webContext
	 *        the current web context used for growl feedback
	 * @return a result wrapping {@code bean}
	 * @throws Exception
	 *         if the import pipeline fails
	 */
	@Override
	@SuppressWarnings({"java:S3776", "java:S6541"}) // complexity OK
	public ServerSideActionResult<ImportExport> execute(ImportExport bean, WebContext webContext)
			throws Exception {

		if (bean.getImportFileAbsolutePath() != null) {

			File importFile = new File(bean.getImportFileAbsolutePath());
			UploadException exception = new UploadException();

			int loadedRows = 0;
			int created = 0;

			Persistence persistence = CORE.getPersistence();
			Customer customer = CORE.getCustomer();
			Module module = customer.getModule(bean.getModuleName());
			Document document = module.getDocument(customer, bean.getDocumentName());

			try (InputStream poiStream = new FileInputStream(importFile)) {

				POISheetLoader loader = new POISheetLoader(poiStream, 0, bean.getModuleName(), bean.getDocumentName(), exception);
				loader.setDebugMode(Boolean.TRUE.equals(bean.getDetailedLogging()));
				if (bean.getLoadType() != null
						&& bean.getLoadType().equals(ImportExportUtil.CREATE_EVERYTHING_EVEN_IF_THERE_MIGHT_BE_DUPLICATES)) {
					loader.setActivityType(LoaderActivityType.CREATE_ALL);
				} else {
					loader.setActivityType(LoaderActivityType.CREATE_FIND);
				}

				// include headers
				if (Boolean.TRUE.equals(bean.getFileContainsHeaders())) {
					loader.setDataIndex(1);

					// verify columns match
					int i = 0;
					boolean moreCells = true;
					while (moreCells) {
						// load until an empty column is found
						String columnName = loader.getStringFieldValue(i, true);
						if (columnName == null || "".equals(columnName.trim()) || i > bean.getImportExportColumns().size()) {
							moreCells = false;
							break;
						}

						// strip any line breaks or tabs in the column name
						columnName = columnName.replace("\n", "").replace("\t", "");

						if (!columnName.equals(bean.getImportExportColumns().get(i).getColumnName())) {
							StringBuilder sb = new StringBuilder();
							sb.append("The column title ").append(OWASP.escapeHtml(bean.getImportExportColumns().get(i).getColumnName()));
							sb.append(" doesn't match the title of the column in the file (").append(OWASP.escapeHtml(columnName)).append(")");
							throw new ValidationException(new Message(
									Binder.createIndexedBinding(ImportExport.importExportColumnsPropertyName, i), sb.toString()));
						}
						i++;
					}

				}

				// and field bindings to loader
				for (ImportExportColumn col : bean.getImportExportColumns()) {

					String resolvedBinding = col.getBindingName();
					if (ImportExportUtil.EXPRESSION.equals(col.getBindingName())) {
						if (col.getBindingExpression() != null) {
							if (col.getBindingExpression().indexOf("{") > -1) {
								resolvedBinding = col.getBindingExpression()
										.substring(col.getBindingExpression().indexOf("{") + 1,
												col.getBindingExpression().lastIndexOf("}"));
							} else {
								resolvedBinding = col.getBindingExpression();
							}
						} else {
							StringBuilder msg = new StringBuilder();
							msg.append("You selected '")
									.append(ImportExportUtil.EXPRESSION)
									.append("' for column ")
									.append(col.getColumnName());
							msg.append(" but have not provided a binding expression.");
							throw new ValidationException(new Message(msg.toString()));
						}
					}
					StringBuilder sb = new StringBuilder();
					sb.append("Adding field with binding ").append(resolvedBinding);

					// add field to loader configuration
					DataFileField f = new DataFileField(resolvedBinding);
					f.setLoadAction(null); // default behaviour
					if (col.getLoadAction() != null) {
						switch (col.getLoadAction()) {
							case confirmValue:
								f.setLoadAction(LoadAction.CONFIRM_VALUE);
								break;
							case lookupContains:
								f.setLoadAction(LoadAction.LOOKUP_CONTAINS);
								break;
							case lookupEquals:
								f.setLoadAction(LoadAction.LOOKUP_EQUALS);
								break;
							case lookupLike:
								f.setLoadAction(LoadAction.LOOKUP_LIKE);
								break;
							case setValue:
								f.setLoadAction(LoadAction.SET_VALUE);
								break;
							default:
								break;
						}
						sb.append(" using load action ").append(col.getLoadAction().toLocalisedDescription());
					}

					if (loader.isDebugMode()) {
						LOGGER.info(sb.toString());
					}
					loader.addField(f);
					if (loader.isDebugMode()) {
						LOGGER.info("Field added at position {}", f.getIndex().toString());
					}
				}

				// save uploaded rows
				while (loader.hasNextData()) {
					loader.nextData();

					// stop at empty row
					if (loader.isNoData()) {
						LOGGER.info("End of import found at {}", loader.getWhere());
						break;
					}

					PersistentBean b = loader.beanResult();

					if (loader.isDebugMode()) {
						if (b == null) {
							LOGGER.info("Loaded failed at {}", loader.getWhere());
						} else {
							LOGGER.info("{} - Loaded successfully", b.getBizKey());
						}
					}
					try {
						String bizKey = (b == null) ? null : b.getBizKey();
						if (b != null && (bizKey == null || bizKey.trim().isEmpty())) {
							String msg = "The new record has no value for bizKey at row " + created + ".";
							ValidationException ve = new ValidationException(new Message(msg));
							throw ve;
						}

						if (b != null) {
							b = persistence.save(b);
							if (loader.isDebugMode()) {
								LOGGER.info("{} - Saved successfully", b.getBizKey());
							}
							persistence.evictCached(b);
							
							// commit and start a new transaction if selected
							if (RollbackErrors.noRollbackErrors.equals(bean.getRollbackErrors())) {
								persistence.commit(false);
								persistence.begin();
							}
							created++;
						}
					} catch (ValidationException ve) {
						LOGGER.error(ve.getMessage(), ve);
						StringBuilder msg = new StringBuilder();
						msg.append(
								"The import succeeded but the imported record could not be saved because imported values were not valid:");
						msg.append("\nCheck upload values and try again.");
						msg.append("\n");
						for (Message m : ve.getMessages()) {
							msg.append("\n").append(m.getText());
						}

						throw new ValidationException(new Message(msg.toString()));
					} catch (OptimisticLockException ole) {
						LOGGER.error(ole.getMessage(), ole);
						StringBuilder msg = new StringBuilder();
						msg.append("The import succeeded but the save failed.");
						msg.append(
								"\nCheck that you don't have duplicates in your file, or multiple rows in your file are finding the same related record, or that other users are not changing related data.");
						throw new ValidationException(new Message(msg.toString()));
					} catch (Exception e) {
						LOGGER.error(e.getMessage(), e);
						StringBuilder msg = new StringBuilder();
						msg.append("The import succeeded but saving the records failed.");
						msg.append(
								"\nCheck that you are uploading to the correct binding and that you have supplied enough information for the results to be saved.");
						throw new ValidationException(new Message(msg.toString()));
					}
					loadedRows++;
				}
			}

			// construct result message
			StringBuilder sb = new StringBuilder();
			if (loadedRows > 0) {
				sb.append("Successfully loaded ").append(loadedRows).append(" rows. ");
				sb.append(created).append(' ').append(document.getLocalisedPluralAlias()).append(" created.");
			} else {
				sb.append("Import unsuccessful. Try again.");
			}
			bean.setResults(sb.toString());
			webContext.growl(MessageSeverity.info, sb.toString());
		}

		return new ServerSideActionResult<>(bean);
	}

	/**
	 * Returns {@link AgentPolicy#human}: a person must confirm each run of this action before it runs for an agent.
	 */
	@Override
	public @Nonnull AgentPolicy getAgentPolicy() {
		return AgentPolicy.human;
	}
}
