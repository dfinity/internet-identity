use crate::storage::account::AccountsCounter;
use ic_stable_structures::storable::Bound;
use ic_stable_structures::Storable;
use minicbor::{Decode, Encode};
use std::borrow::Cow;

#[derive(Encode, Decode, Clone, Debug, Ord, Eq, PartialEq, PartialOrd, Default)]
#[cbor(map)]
pub struct StorableAccountsCounter {
    #[n(0)]
    pub stored_accounts: u64,
    #[n(1)]
    pub stored_account_references: u64,
    /// How many attribute choices the identity keeps over all of its accounts. `None` if it
    /// never kept one, and always `None` on the counter of the whole canister.
    #[n(2)]
    pub stored_attribute_decisions: Option<u64>,
}

impl Storable for StorableAccountsCounter {
    fn to_bytes(&self) -> Cow<'_, [u8]> {
        let mut buffer = Vec::new();
        minicbor::encode(self, &mut buffer).expect("failed to encode StorableAccountsCounter");
        Cow::Owned(buffer)
    }

    fn from_bytes(bytes: Cow<'_, [u8]>) -> Self {
        minicbor::decode(&bytes).expect("failed to decode StorableAccountsCounter")
    }

    const BOUND: Bound = Bound::Unbounded;
}

impl From<StorableAccountsCounter> for AccountsCounter {
    fn from(value: StorableAccountsCounter) -> Self {
        AccountsCounter {
            stored_accounts: value.stored_accounts,
            stored_account_references: value.stored_account_references,
        }
    }
}
