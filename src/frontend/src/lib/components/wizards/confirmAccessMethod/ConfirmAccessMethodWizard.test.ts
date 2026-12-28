import { render } from "svelte/server";
import { beforeEach, describe, expect, it, vi } from "vitest";

type NavigationHandler = (
  navigation: Record<"from" | "to", { url: URL }>,
) => void;

const { onNavigate, Dialog, cancelRegistration } = vi.hoisted(() => ({
  onNavigate: vi.fn<(handler: NavigationHandler) => void>(),
  Dialog: vi.fn<(renderer: unknown, props: { onClose: () => void }) => void>(),
  cancelRegistration: vi.fn(() => Promise.resolve()),
}));

vi.mock("$app/navigation", () => ({ onNavigate }));

vi.mock("$lib/components/ui/Dialog.svelte", () => ({ default: Dialog }));

vi.mock("$lib/flows/confirmAccessMethodFlow.svelte", () => ({
  ConfirmAccessMethodFlow: class {
    cancelRegistration = cancelRegistration;
  },
}));

import ConfirmAccessMethodWizard from "./ConfirmAccessMethodWizard.svelte";

const navigate = (from: string, to: string) =>
  onNavigate.mock.calls.forEach(([handler]) =>
    handler({
      from: { url: new URL(from, "https://id.ai") },
      to: { url: new URL(to, "https://id.ai") },
    }),
  );

// The wizard is rendered on the server, where it never unmounts, so a cancellation
// here is one that doesn't wait for the dialog's closing transition.
describe("ConfirmAccessMethodWizard", () => {
  const onClose = vi.fn();

  beforeEach(() => {
    vi.clearAllMocks();
    void render(ConfirmAccessMethodWizard, {
      props: { onConfirm: vi.fn(), onError: vi.fn(), onClose },
    }).body;
  });

  it("cancels the pairing at once when the dialog is closed", () => {
    Dialog.mock.calls[0][1].onClose();

    expect(cancelRegistration).toHaveBeenCalledOnce();
    expect(onClose).toHaveBeenCalledOnce();
  });

  it("cancels the pairing at once when the user leaves the page", () => {
    navigate("/manage/access", "/manage");

    expect(cancelRegistration).toHaveBeenCalledOnce();
  });

  it("keeps the pairing when only the search parameters change", () => {
    navigate("/manage/access?activate=abcde", "/manage/access");

    expect(onNavigate).toHaveBeenCalled();
    expect(cancelRegistration).not.toHaveBeenCalled();
  });
});
