package org.skyve.admin.web;

import org.skyve.CORE;
import org.skyve.impl.web.faces.FacesAction;
import org.skyve.impl.web.faces.views.PublicFacesView;
import org.skyve.persistence.Persistence;

import jakarta.annotation.Nullable;
import jakarta.enterprise.context.RequestScoped;
import jakarta.faces.context.FacesContext;
import jakarta.inject.Inject;
import jakarta.inject.Named;
import modules.admin.Communication.CommunicationService;
import modules.admin.Subscription.SubscriptionService;
import modules.admin.domain.Communication;

/**
 * Processes public unsubscribe requests for email communications.
 */
@RequestScoped
@Named("adminUnsubscribe")
public class UnsubscribeView extends PublicFacesView {
	private static final long serialVersionUID = 6713621260342289323L;
	@Inject 
	@SuppressWarnings("java:S6813") // allow member injection
	private transient SubscriptionService subscriptionService;
	@Inject
	@SuppressWarnings("java:S6813") // allow member injection
	private transient CommunicationService communicationService;

	// indicates if the RSVP processing on HTTP GET was successful or not
	private boolean success = false;

	/**
	 * Indicates whether unsubscribe processing succeeded.
	 *
	 * @return {@code true} when the supplied communication request was valid
	 */
	public boolean isSuccess() {
		return success;
	}

	/**
	 * Validates request parameters and performs unsubscribe on first render.
	 */
	@Override
	public void preRender() {
		// Name a module so that the harness doesn't look for a home module.
		// It throws when the public user's roles give access to no menu, as with admin's Anonymous role.
		setBizModuleParameter(Communication.MODULE_NAME);
		super.preRender();
		
		new FacesAction<Void>() {
			@Override
			public @Nullable Void callback() throws Exception {
				FacesContext fc = FacesContext.getCurrentInstance();
				if (! fc.isPostback()) {
					initialise();
					
					String bizCustomer = getBizCustomerParameter();
					String communicationId = getBizIdParameter();
					String receiverIdentifier = fc.getExternalContext().getRequestParameterMap().get("r");

					Persistence p = CORE.getPersistence();
					boolean communicationExists = communicationService.anonymouslyCommunicationExists(p, bizCustomer, communicationId);
					if (communicationExists) {

						boolean subscriptionExists = subscriptionService.anonymouslySubscriptionExists(p, bizCustomer, communicationId, receiverIdentifier);
						if (!subscriptionExists) {
							subscriptionService.anonymouslyUnsubscribe(p, bizCustomer, communicationId, receiverIdentifier);
						}

						// return true if the communication checks out - as this
						// is a legitimate request
						success = true;
					}
				}

				return null;
			}
		}.execute();
	}

	/**
	 * Does nothing, as this page has no document or list to load.
	 * The bizId parameter identifies a communication, not a record of the public user's home document.
	 * {@link #preRender()} initialises the view.
	 */
	@Override
	protected void coldHit() {
		// nothing to load
	}
}
