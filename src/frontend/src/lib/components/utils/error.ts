import {
  isWebAuthnCancelError,
  WebAuthnCredentialMissingError,
} from "$lib/utils/webAuthnErrorUtils";
import { toaster } from "$lib/components/utils/toaster";
import { isCanisterError } from "$lib/utils/utils";
import type {
  AuthnMethodConfirmationError,
  AuthnMethodMetadataReplaceError,
  CheckCaptchaError,
  CreateAccountError,
  IdRegFinishError,
  IdRegStartError,
  OpenIdCredentialAddError,
  OpenIdCredentialRemoveError,
  OpenIdDelegationError,
} from "$lib/generated/internet_identity_types";
import {
  OAuthProviderError,
  PopupBlockedError,
  isOpenIdCancelError,
} from "$lib/utils/openID";
import {
  AuthenticationV2Events,
  authenticationV2Funnel,
} from "$lib/utils/analytics/authenticationV2Funnel";
import { t } from "$lib/stores/locale.store";

export const handleError = (error: unknown) => {
  if (error instanceof PopupBlockedError) {
    toaster.warning({
      title: t`Pop-up blocked`,
      description: t`Your browser blocked the sign-in window. Try again. If it keeps happening, check your browser's pop-up settings.`,
    });
    return;
  }

  // Handle browser errors
  if (isWebAuthnCancelError(error) || isOpenIdCancelError(error)) {
    toaster.info({
      title: t`Operation canceled`,
      description: t`The interaction was canceled or timed out. Please try again.`,
    });
    return;
  }

  // The WebAuthn ceremony returned no passkey without reporting an error. This
  // is a rare, hard-to-reproduce edge case, so keep the toast message itself
  // non-technical but offer a "copy details" action that puts the full
  // diagnostic (origins and user agent — II's own config, no user data) on the
  // clipboard for a support report, and log the error with its full context.
  if (error instanceof WebAuthnCredentialMissingError) {
    // Log the error itself (keeping its stack) alongside the context, so the
    // failing step can be told apart across registration, migration, access-
    // method management and sign-in.
    console.error(error, error.context);
    const { ceremony, origin, rpId, primaryOrigin, userAgent } = error.context;
    const diagnosticDetails = `${ceremony} · ${origin} · rp ${rpId ?? "default"} · primary ${primaryOrigin ?? "none"} · ${userAgent}`;
    toaster.error({
      duration: Infinity,
      closable: true,
      title:
        ceremony === "create"
          ? t`Couldn't add your passkey`
          : t`Couldn't sign in with your passkey`,
      description: t`Your browser didn't return a passkey. Please try again.`,
      action: {
        label: t`Copy details`,
        onClick: () => {
          // Best-effort copy for a support report; the details are also in the
          // console. Running the write inside a promise lets the one handler
          // swallow both a rejected clipboard and a synchronous throw when the
          // Clipboard API is unavailable (e.g. an insecure context).
          void Promise.resolve()
            .then(() => navigator.clipboard.writeText(diagnosticDetails))
            .catch(() => {});
        },
      },
    });
    return;
  }

  // OAuth provider returned `error=…` in the callback fragment (RFC 6749
  // §4.1.2.1 / 4.2.2.1). Surface the provider's own description so a
  // misconfigured OAuth/OpenID app (e.g. an Okta SSO set to
  // `response_types=[code]` only, or a botched direct-Google config)
  // doesn't look like an II bug. `ssoErrorMessage` gives more specific
  // guidance on the SSO wizard and the 1-click SSO page; this branch covers
  // callers (direct-OpenID entry points) that route
  // through `handleError` instead. Wording is provider-agnostic here
  // because this path handles both SSO and direct providers.
  if (error instanceof OAuthProviderError) {
    toaster.error({
      title: t`OAuth provider returned "${error.error}"`,
      description:
        error.errorDescription !== undefined &&
        error.errorDescription.length > 0
          ? error.errorDescription
          : t`Ask your administrator to check the provider's OAuth configuration.`,
    });
    return;
  }

  // Handle canister errors
  if (
    isCanisterError<
      | IdRegStartError
      | IdRegFinishError
      | CheckCaptchaError
      | CreateAccountError
      | OpenIdCredentialAddError
      | OpenIdCredentialRemoveError
      | OpenIdDelegationError
      | AuthnMethodConfirmationError
      | AuthnMethodMetadataReplaceError
    >(error)
  ) {
    switch (error.type) {
      case "RateLimitExceeded":
        toaster.error({
          title: t`It seems like registration is unavailable at this moment`,
        });
        break;
      case "InvalidCaller":
      case "UnexpectedCall":
      case "NoRegistrationFlow":
        toaster.error({
          title: t`Something went wrong during registration`,
        });
        break;
      case "InvalidAuthnMethod":
      case "StorageError":
        toaster.error({
          title: t`Something went wrong during registration`,
          description: error.value(error.type),
        });
        break;
      case "AccountLimitReached":
        toaster.warning({
          title: t`Limit reached`,
          description: t`No more additional accounts can be created`,
        });
        break;
      case "OpenIdCredentialAlreadyRegistered":
        toaster.error({
          title: t`This account is already linked to another identity`,
        });
        break;
      case "JwtVerificationFailed":
        toaster.error({
          title: t`Authorization invalid`,
          description: t`There was an error verifying your account — please try again.`,
        });
        // This is triggered also with errors from the dashboard.
        // Plausible Funnels filter by the user triggering specific events before.
        // Triggering the error here, means we'll get the total of these errors.
        authenticationV2Funnel.trigger(
          AuthenticationV2Events.JwtVerificationFailed,
        );
        break;
      case "JwtExpired":
        toaster.error({
          title: t`Expired JWT`,
          description: t`The JWT has expired — please try again in a few minutes.`,
        });
        // This is triggered also with errors from the dashboard.
        // Plausible Funnels filter by the user triggering specific events before.
        // Triggering the error here, means we'll get the total of these errors.
        authenticationV2Funnel.trigger(
          AuthenticationV2Events.JwtVerificationExpired,
        );
        break;
      case "OpenIdCredentialNotFound":
        toaster.error({
          title: t`This account has already been unlinked`,
        });
        break;
      case "NoSuchAnchor":
        // Normally handled up the stack (the auth flows turn it into the
        // "not connected yet" sign-up prompt); reaching here means it wasn't.
        toaster.error({
          title: t`This account isn't linked to an identity`,
        });
        break;
      case "NoSuchDelegation":
        toaster.error({
          title: t`Something went wrong during sign-in`,
          description: t`The delegation could not be found — please try again.`,
        });
        break;
      case "SsoDomainMismatch": {
        // The credential is linked to an identity, but through another SSO
        // domain than the one just entered; signing up would be rejected as a
        // duplicate, so point the user at the domain it is linked through.
        const registeredDomain = error.value(error.type)
          .registered_sso_domain[0];
        toaster.error({
          title: t`This account is linked through a different SSO domain`,
          description:
            registeredDomain !== undefined
              ? t`Sign in with the domain it is linked through: ${registeredDomain}.`
              : t`Sign in with the domain it was originally linked through.`,
        });
        break;
      }
      case "RegistrationModeOff":
        toaster.error({
          title: t`Device registration closed`,
          description: t`Too many attempts or time has expired.`,
        });
        break;
      case "AlreadyInProgress":
      case "WrongSolution":
      case "WrongCode":
        // Should be handled up the stack; reaching here means they weren't.
        toaster.error({
          title: t`Unhandled error`,
          description: error.type,
        });
        console.error(error);
        break;
      case "AuthnMethodNotFound":
        toaster.error({
          title: t`Authentication method not found`,
        });
        break;
      case "InvalidMetadata":
        toaster.error({
          title: t`Invalid metadata. ${error.value(error.type)}`,
        });
        break;
      case "NameTooLong":
      case "Unauthorized":
      case "NoAuthnMethodToConfirm":
      case "SsoNormalLoginRequired":
        // Shouldn't have happened; reaching here means they weren't avoided.
        toaster.error({
          title: t`Unexpected error`,
          description: error.type,
        });
        console.error(error);
        break;
      case "InternalCanisterError":
        // Should never happen; reaching here means there's a technical issue.
        toaster.error({
          title: t`An internal error occurred`,
          description: error.value(error.type),
        });
        console.error(error);
        break;
      default: {
        // Should be avoided; reaching here means an error is missing above.
        void (error.type satisfies never);
        toaster.error({
          title: t`Unknown error`,
          description: error.type,
        });
        console.error(error);
      }
    }
    return;
  }

  // Handle unexpected errors
  toaster.error({
    title: t`Unexpected error`,
    description: error instanceof Error ? error.message : undefined,
  });
  console.error(error);
};
