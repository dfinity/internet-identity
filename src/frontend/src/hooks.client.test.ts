import { init } from "./hooks.client";
import { initGlobals } from "$lib/globals";
import { redirectToPrimaryOrigin } from "$lib/utils/primaryOrigin";

vi.mock("$lib/globals", () => ({ initGlobals: vi.fn() }));
vi.mock("$lib/utils/primaryOrigin", () => ({
  redirectToPrimaryOrigin: vi.fn(() => true),
}));

describe("init", () => {
  afterEach(() => vi.restoreAllMocks());

  it("goes on where local storage can't be accessed", async () => {
    vi.spyOn(console, "error").mockImplementation(() => {});
    const removeItem = vi
      .spyOn(Storage.prototype, "removeItem")
      .mockImplementation(() => {
        throw new DOMException("denied", "SecurityError");
      });

    await init();

    expect(removeItem).toHaveBeenCalledWith("ii-last-shared-emails");
    expect(initGlobals).toHaveBeenCalledOnce();
    expect(redirectToPrimaryOrigin).toHaveBeenCalledOnce();
  });
});
