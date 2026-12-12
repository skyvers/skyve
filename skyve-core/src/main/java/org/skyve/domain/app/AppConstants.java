package org.skyve.domain.app;

/**
 * Defines shared constant values for the built-in Skyve admin application.
 *
 * <p>Includes module names, document names, attribute names, action names,
 * and job names used by generated code and framework services.
 */
public final class AppConstants {
	// Modules
	public static final String ADMIN_MODULE_NAME = "admin";

	// Documents
	public static final String AUDIT_DOCUMENT_NAME = "Audit";
	public static final String CHANGE_PASSWORD_DOCUMENT_NAME = "ChangePassword";
	public static final String CONTACT_DOCUMENT_NAME = "Contact";
	public static final String COMMUNICATION_DOCUMENT_NAME = "Communication";
	public static final String COMMNICATION_TEMPLATE_DOCUMENT_NAME = "CommunicationTemplate";
	public static final String CONFIGURATION_DOCUMENT_NAME = "Configuration";
	public static final String DOCUMENT_NUMBER_DOCUMENT_NAME = "DocumentNumber";
	public static final String DYNAMIC_ENTITY_DOCUMENT_NAME = "DynamicEntity";
	public static final String DYNAMIC_RELATION_DOCUMENT_NAME = "DynamicRelation";
	public static final String GENERIC_DOCUMENT_NAME = "Generic";
	public static final String GROUP_DOCUMENT_NAME = "Group";
	public static final String GROUP_ROLE_DOCUMENT_NAME = "GroupRole";
	/** The admin document of one column of an import or export. */
	public static final String IMPORT_EXPORT_COLUMN_DOCUMENT_NAME = "ImportExportColumn";
	public static final String JOB_DOCUMENT_NAME = "Job";
	public static final String JOB_SCHEDULE_DOCUMENT_NAME = "JobSchedule";
	public static final String MAIL_LOG_DOCUMENT_NAME = "MailLog";
	/** The admin document that logs each message auditor's search and thread opened. */
	public static final String MESSAGE_AUDIT_LOG_DOCUMENT_NAME = "MessageAuditLog";
	/** The admin document that hides a cockpit message deleted after its edit window. */
	public static final String MESSAGE_DELETION_DOCUMENT_NAME = "MessageDeletion";
	/** The admin document of one cockpit message in a thread. */
	public static final String MESSAGE_DOCUMENT_NAME = "Message";
	/** The admin document of a cockpit message thread: a direct thread, a channel or a record thread. */
	public static final String MESSAGE_THREAD_DOCUMENT_NAME = "MessageThread";
	/** The admin document of one user's membership of a cockpit message thread. */
	public static final String MESSAGE_THREAD_MEMBER_DOCUMENT_NAME = "MessageThreadMember";
	public static final String NOTIFICATION_DOCUMENT_NAME = "Notification";
	public static final String REMINDER_DOCUMENT_NAME = "Reminder";
	public static final String REPORT_DATASET_DOCUMENT_NAME = "ReportDataset";
	public static final String REPORT_PARAMETER_DOCUMENT_NAME = "ReportParameter";
	public static final String REPORT_TEMPLATE_DOCUMENT_NAME = "ReportTemplate";
	public static final String SECURITY_LOG_DOCUMENT_NAME = "SecurityLog";
	public static final String SELF_REGISTRATION_DOCUMENT_NAME = "SelfRegistration";
	public static final String SNAPSHOT_DOCUMENT_NAME = "Snapshot";
	public static final String SUBSCRIPTION_DOCUMENT_NAME = "Subscription";
	public static final String TAG_DOCUMENT_NAME = "Tag";
	public static final String TAGGED_DOCUMENT_NAME = "Tagged";
	public static final String USER_DOCUMENT_NAME = "User";
	public static final String USER_LOGIN_RECORD_DOCUMENT_NAME = "UserLoginRecord";
	public static final String USER_MONTHLY_HITS_DOCUMENT_NAME = "UserMonthlyHits";
	public static final String USER_ROLE_DOCUMENT_NAME = "UserRole";

	// Attributes
	/** A tag's attribute naming the document its action applies to. */
	public static final String ACTION_DOCUMENT_NAME_ATTRIBUTE_NAME = "actionDocumentName";
	/** A tag's attribute naming the module of the document its action applies to. */
	public static final String ACTION_MODULE_NAME_ATTRIBUTE_NAME = "actionModuleName";
	public static final String ATTRIBUTE_NAME_ATTRIBUTE_NAME = "attributeName";
	public static final String BEAN_BIZID_ATTRIBUTE_NAME = "beanBizId";
	public static final String BEAN_DOCUMENT_NAME_ATTRIBUTE_NAME = "beanDocumentName";
	public static final String BEAN_MODULE_NAME_ATTRIBUTE_NAME = "beanModuleName";
	public static final String CONFIRM_PASSWORD_ATTRIBUTE_NAME = "confirmPassword";
	public static final String CONTACT_ATTRIBUTE_NAME = "contact";
	public static final String CONTACT_TYPE_ATTRIBUTE_NAME = "contactType";
	public static final String DATA_SENSITIVITY_ATTRIBUTE_NAME = "dataSensitivity";
	public static final String DECLINED_ATTRIBUTE_NAME = "declined";
	public static final String DESCRIPTION_ATTRIBUTE_NAME = "description";
	public static final String DISPLAY_NAME_ATTRIBUTE_NAME = "displayName";
	public static final String DOCUMENT_NAME_ATTRIBUTE_NAME = "documentName";
	public static final String DOCUMENT_NUMBER_ATTRIBUTE_NAME = "documentNumber";
	public static final String EMAIL1_ATTRIBUTE_NAME = "email1";
	public static final String ENABLED_ATTRIBUTE_NAME = "enabled";
	public static final String END_TIME_ATTRIBUTE_NAME = "endTime";
	public static final String FAILED_ATTRIBUTE_NAME = "failed";
	public static final String FROM_EMAIL_ATTRIBUTE_NAME = "fromEmail";
	public static final String FIELDS_ATTRIBUTE_NAME = "fields";
	public static final String GROUPS_ATTRIBUTE_NAME = "groups";
	public static final String INCLUDE_CONTENT_ATTRIBUTE_NAME = "includeContent";
	public static final String INCLUDE_AUDITS_ATTRIBUTE_NAME = "includeAuditLog";
	public static final String IP_ADDRESS_ATTRIBUTE_NAME = "ipAddress";
	public static final String LOG_ATTRIBUTE_NAME = "log";
	public static final String LOGIN_DATE_TIME_ATTRIBUTE_NAME = "loginDateTime";
	public static final String MEMO_1_ATTRIBUTE_NAME = "memo1";
	public static final String MODULE_NAME_ATTRIBUTE_NAME = "moduleName";
	public static final String NAME_ATTRIBUTE_NAME = "name";
	public static final String NEW_PASSWORD_ATTRIBUTE_NAME = "newPassword";
	public static final String OLD_PASSWORD_ATTRIBUTE_NAME = "oldPassword";
	public static final String ORDINAL_ATTRIBUTE_NAME = "ordinal";
	public static final String PASSWORD_ATTRIBUTE_NAME = "password";
	public static final String PASSWORD_LAST_CHANGED_ATTRIBUTE_NAME = "passwordLastChanged";
	public static final String PASSWORD_RESET_EMAIL_BODY_ATTRIBUTE_NAME = "passwordResetEmailBody";
	public static final String PASSWORD_RESET_EMAIL_SUBJECT_ATTRIBUTE_NAME = "passwordResetEmailSubject";
	/**
	 * The persistence stash key that marks a password change as a reset by token, the only change that does not
	 * give the old password. Set by the framework around the change; consumed by the change-password action.
	 */
	public static final String PASSWORD_RESET_STASH_KEY = "skyve.passwordReset";
	public static final String PASSWORD_RESET_TOKEN_ATTRIBUTE_NAME = "passwordResetToken";
	public static final String PASSWORD_RESET_TOKEN_EXPIRY_MINUTES_ATTRIBUTE_NAME = "passwordResetTokenExpiryMinutes";
	public static final String PASSWORD_RESET_TOKEN_CREATION_TIMESTAMP_ATTRIBUTE_NAME = "passwordResetTokenCreationTimestamp";
	public static final String PERCENTAGE_COMPLETE_ATTRIBUTE_NAME = "percentComplete";
	public static final String QUERY_NAME_ATTRIBUTE_NAME = "queryName";
	public static final String RECEIVER_IDENTIFIER_ATTRIBUTE_NAME = "receiverIdentifier";
	public static final String RELATED_ID_ATTRIBUTE_NAME = "relatedId";
	public static final String RESULTS_ATTRIBUTE_NAME = "results";
	public static final String ROLE_NAME_ATTRIBUTE_NAME = "roleName";
	public static final String ROLES_ATTRIBUTE_NAME = "roles";
	public static final String SEQUENCE_NAME_ATTRIBUTE_NAME = "sequenceName";
	public static final String SNAPSHOT_ATTRIBUTE_NAME = "snapshot";
	public static final String START_TIME_ATTRIBUTE_NAME = "startTime";
	public static final String STATUS_ATTRIBUTE_NAME = "status";
	public static final String TAG_ATTRIBUTE_NAME = "tag";
	public static final String TAGGED_MODULE_ATTRIBUTE_NAME = "taggedModule";
	public static final String TAGGED_DOCUMENT_ATTRIBUTE_NAME = "taggedDocument";
	public static final String TAGGED_BIZID_ATTRIBUTE_NAME = "taggedBizId";
	public static final String TEMPLATE_NAME_ATTRIBUTE_NAME = "templateName";
	public static final String USER_ATTRIBUTE_NAME = "user";
	public static final String USER_NAME_ATTRIBUTE_NAME = "userName";

	// Actions
	public static final String MAKE_PASSWORD_CHANGE_ACTION_NAME = "MakePasswordChange";
	public static final String RESEND_ACTIVATION_ACTION_NAME = "ResendActivation";
	
	// Jobs
	public static final String PROCESS_COMMUNICATIONS_FOR_TAG_JOB_NAME = "jProcessCommunicationsForTag";
	
	private AppConstants() {
		// prevent instantiation
	}
}
