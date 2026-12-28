use crate::notifications::webpush::fixtures::subscription_at;
use crate::openid::OpenIdCredential;
use crate::storage::anchor::{Anchor, AnchorError, Device};
use candid::Principal;
use internet_identity_interface::internet_identity::types::{
    AnchorNumber, DeviceData, DeviceProtection, KeyType, MetadataEntry, MetadataEntryV2, Purpose,
    Timestamp,
};
use serde_bytes::ByteBuf;
use std::collections::{BTreeSet, HashMap};

const TEST_CALLER_PUBKEY: [u8; 10] = [0, 1, 2, 3, 4, 5, 6, 7, 8, 9];

const ANCHOR_NUMBER: AnchorNumber = 10_000;

#[test]
fn should_add_device() {
    let mut anchor = Anchor::new(ANCHOR_NUMBER, 0);
    anchor.add_device(sample_device()).unwrap();

    assert_eq!(anchor.devices, vec![sample_device()])
}

#[test]
fn should_remove_device() {
    let mut anchor = Anchor::new(ANCHOR_NUMBER, 0);
    anchor.add_device(sample_device()).unwrap();
    assert_eq!(anchor.devices, vec![sample_device()]);

    anchor.remove_device(&sample_device().pubkey).unwrap();

    assert_eq!(anchor.devices, vec![]);
}

#[test]
fn should_modify_device() {
    let mut anchor = Anchor::new(ANCHOR_NUMBER, 0);
    let mut device = sample_device();
    anchor.add_device(device.clone()).unwrap();
    device.alias = "modified alias".to_string();

    anchor
        .modify_device(&device.pubkey, device.clone())
        .unwrap();

    assert_eq!(anchor.devices, vec![device]);
}

#[test]
fn should_enforce_max_number_of_devices() {
    let mut anchor = Anchor::new(ANCHOR_NUMBER, 0);
    for i in 0..20 {
        anchor.add_device(device(i)).unwrap();
    }

    let result = anchor.add_device(device(20));

    assert!(matches!(result, Err(AnchorError::TooManyDevices { .. })));
    assert_eq!(anchor.devices().len(), 20);
}

#[test]
fn should_enforce_pubkey_limit() {
    let mut anchor = Anchor::new(ANCHOR_NUMBER, 0);
    let mut device = sample_device();
    device.pubkey = ByteBuf::from([0; 301]);

    let result = anchor.add_device(device);

    assert!(matches!(
        result,
        Err(AnchorError::DeviceLimitExceeded { .. })
    ));
    assert!(anchor.devices().is_empty());
}

#[test]
fn should_enforce_credential_id_limit() {
    let mut anchor = Anchor::new(ANCHOR_NUMBER, 0);
    let mut device = sample_device();
    device.credential_id = Some(ByteBuf::from([0; 351]));

    let result = anchor.add_device(device);

    assert!(matches!(
        result,
        Err(AnchorError::DeviceLimitExceeded { .. })
    ));
    assert!(anchor.devices().is_empty());
}

#[test]
fn should_enforce_alias_limit() {
    let mut anchor = Anchor::new(ANCHOR_NUMBER, 0);
    let mut device = sample_device();
    device.alias = "a".repeat(65);

    let result = anchor.add_device(device);

    assert!(matches!(
        result,
        Err(AnchorError::DeviceLimitExceeded { .. })
    ));
    assert!(anchor.devices().is_empty());
}

#[test]
fn should_enforce_unique_device_keys() {
    let mut anchor = Anchor::new(ANCHOR_NUMBER, 0);
    anchor.add_device(sample_device()).unwrap();

    let result = anchor.add_device(sample_device());

    assert!(matches!(result, Err(AnchorError::DuplicateDevice { .. })));
    assert_eq!(anchor.devices().len(), 1);
}

#[test]
fn should_enforce_cumulative_device_limit() {
    let mut anchor = Anchor::new(ANCHOR_NUMBER, 0);

    for i in 0..8 {
        anchor.add_device(large_device(i)).unwrap();
    }
    let device = Device {
        pubkey: Default::default(),
        alias: "a".repeat(64),
        credential_id: Some(ByteBuf::from([0; 100])),
        aaguid: None,
        purpose: Purpose::Recovery,
        key_type: KeyType::Unknown,
        protection: DeviceProtection::Unprotected,
        origin: None,
        last_usage_timestamp: None,
        created_at_ns: None,
        metadata: None,
    };

    let result = anchor.add_device(device);

    assert!(matches!(
        result,
        Err(AnchorError::CumulativeDataLimitExceeded { .. })
    ));
    assert_eq!(anchor.devices().len(), 8);
}

#[test]
fn should_enforce_cumulative_size_limit_on_identity_metadata() {
    let mut anchor = Anchor::new(ANCHOR_NUMBER, 0);

    let metadata = HashMap::from_iter(vec![(
        "some key".to_string(),
        MetadataEntry::String("a".repeat(5001)),
    )]);

    let result = anchor.replace_identity_metadata(metadata);

    assert!(matches!(
        result,
        Err(AnchorError::CumulativeDataLimitExceeded { .. })
    ));
    assert!(anchor.identity_metadata().is_none());
}

#[test]
fn should_enforce_cumulative_size_limit_on_device_and_metadata() {
    let mut anchor = Anchor::new(ANCHOR_NUMBER, 0);

    for i in 0..8 {
        anchor.add_device(large_device(i)).unwrap();
    }
    let metadata = HashMap::from_iter(vec![(
        "some key".to_string(),
        MetadataEntry::String("a".repeat(2000)),
    )]);

    let result = anchor.replace_identity_metadata(metadata);

    assert!(matches!(
        result,
        Err(AnchorError::CumulativeDataLimitExceeded { .. })
    ));
    assert!(anchor.identity_metadata().is_none());
}

#[test]
fn should_enforce_single_recovery_phrase() {
    let mut anchor = Anchor::new(ANCHOR_NUMBER, 0);

    anchor
        .add_device(recovery_phrase(0, DeviceProtection::Unprotected))
        .unwrap();
    let result = anchor.add_device(recovery_phrase(1, DeviceProtection::Unprotected));

    assert!(matches!(result, Err(AnchorError::MultipleRecoveryPhrases)));
    assert_eq!(anchor.devices().len(), 1);
}

#[test]
fn should_allow_protection_only_on_recovery_phrases() {
    let mut anchor = Anchor::new(ANCHOR_NUMBER, 0);

    let result = anchor.add_device(Device {
        pubkey: Default::default(),
        alias: "".to_string(),
        credential_id: None,
        aaguid: None,
        purpose: Purpose::Recovery,
        key_type: KeyType::Unknown,
        protection: DeviceProtection::Protected,
        origin: None,
        last_usage_timestamp: None,
        created_at_ns: None,
        metadata: None,
    });

    assert!(matches!(
        result,
        Err(AnchorError::InvalidDeviceProtection { .. })
    ));
    assert!(anchor.devices().is_empty());
}

#[test]
fn should_prevent_mutation_when_invariants_are_violated() {
    let mut device1 = recovery_phrase(1, DeviceProtection::Unprotected);
    let mut anchor = Anchor {
        browsers: vec![],
        next_browser_id: 0,
        session_count: 0,
        anchor_number: ANCHOR_NUMBER,
        devices: vec![
            device1.clone(),
            recovery_phrase(2, DeviceProtection::Unprotected),
        ],
        openid_credentials: vec![],
        email_recovery: vec![],
        verified_emails: vec![],
        metadata: None,
        name: None,
        created_at: None,
    };

    device1.alias = "new alias".to_string();
    let result = anchor.modify_device(&device1.pubkey.clone(), device1);
    assert!(matches!(result, Err(AnchorError::MultipleRecoveryPhrases)));
    assert_eq!(anchor.devices().len(), 2);
}

#[test]
fn should_prevent_addition_when_invariants_are_violated() {
    let mut anchor = Anchor {
        browsers: vec![],
        next_browser_id: 0,
        session_count: 0,
        anchor_number: ANCHOR_NUMBER,
        devices: vec![
            recovery_phrase(1, DeviceProtection::Unprotected),
            recovery_phrase(2, DeviceProtection::Unprotected),
        ],
        openid_credentials: vec![],
        email_recovery: vec![],
        verified_emails: vec![],
        metadata: None,
        name: None,
        created_at: None,
    };

    let result = anchor.add_device(sample_device());
    assert!(matches!(result, Err(AnchorError::MultipleRecoveryPhrases)));
    assert_eq!(anchor.devices().len(), 2);
}

#[test]
fn should_allow_removal_when_invariants_are_violated() {
    let device1 = recovery_phrase(1, DeviceProtection::Unprotected);
    let mut anchor = Anchor {
        browsers: vec![],
        next_browser_id: 0,
        session_count: 0,
        anchor_number: ANCHOR_NUMBER,
        devices: vec![
            device1.clone(),
            recovery_phrase(2, DeviceProtection::Unprotected),
        ],
        openid_credentials: vec![],
        email_recovery: vec![],
        verified_emails: vec![],
        metadata: None,
        name: None,
        created_at: None,
    };

    anchor.remove_device(&device1.pubkey).unwrap();

    assert_eq!(anchor.devices().len(), 1);
}

#[test]
fn should_enforce_caller_on_removal_of_protected_devices() {
    let device1 = recovery_phrase(1, DeviceProtection::Protected);
    let mut anchor = Anchor::new(ANCHOR_NUMBER, 0);
    anchor.add_device(device1.clone()).unwrap();

    let result = anchor.remove_device(&device1.pubkey);

    assert!(matches!(
        result,
        Err(AnchorError::MutationNotAllowed { .. })
    ));
    assert_eq!(anchor.devices().len(), 1);
}

#[test]
fn should_enforce_caller_on_modification_of_protected_devices() {
    let mut device1 = recovery_phrase(1, DeviceProtection::Protected);
    let mut anchor = Anchor::new(ANCHOR_NUMBER, 0);
    anchor.add_device(device1.clone()).unwrap();

    device1.alias = "new alias".to_string();

    let result = anchor.modify_device(&device1.pubkey.clone(), device1);

    assert!(matches!(
        result,
        Err(AnchorError::MutationNotAllowed { .. })
    ));
    assert_eq!(anchor.devices()[0].alias, "recovery phrase 1");
}

#[test]
fn should_allow_removal_of_protected_device_with_matching_caller() {
    let mut device1 = recovery_phrase(1, DeviceProtection::Protected);
    device1.pubkey = ByteBuf::from(TEST_CALLER_PUBKEY);

    let mut anchor = Anchor::new(ANCHOR_NUMBER, 0);
    anchor.add_device(device1.clone()).unwrap();

    anchor.remove_device(&device1.pubkey).unwrap();

    assert!(anchor.devices.is_empty());
}

#[test]
fn should_allow_modification_of_protected_device_with_matching_caller() {
    let mut device1 = recovery_phrase(1, DeviceProtection::Protected);
    device1.pubkey = ByteBuf::from(TEST_CALLER_PUBKEY);

    let mut anchor = Anchor::new(ANCHOR_NUMBER, 0);
    anchor.add_device(device1.clone()).unwrap();

    device1.alias = "new alias".to_string();

    anchor
        .modify_device(&device1.pubkey.clone(), device1)
        .unwrap();

    assert_eq!(anchor.devices()[0].alias, "new alias");
}

#[test]
fn should_not_remove_unknown_device() {
    let mut anchor = Anchor::new(ANCHOR_NUMBER, 0);
    anchor.add_device(sample_device()).unwrap();

    let result = anchor.remove_device(&device(1).pubkey);

    assert!(matches!(result, Err(AnchorError::NotFound { .. })));
    assert_eq!(anchor.devices().len(), 1);
}

#[test]
fn should_not_modify_unknown_device() {
    let mut anchor = Anchor::new(ANCHOR_NUMBER, 0);
    anchor.add_device(sample_device()).unwrap();

    let result = anchor.modify_device(&device(1).pubkey, device(1));

    assert!(matches!(result, Err(AnchorError::NotFound { .. })));
    assert_eq!(anchor.devices()[0], sample_device());
}

#[test]
fn should_not_allow_modification_of_device_key() {
    let mut anchor = Anchor::new(ANCHOR_NUMBER, 0);
    anchor.add_device(sample_device()).unwrap();

    let result = anchor.modify_device(&sample_device().pubkey, device(1));

    assert!(matches!(result, Err(AnchorError::CannotModifyDeviceKey)));
    assert_eq!(anchor.devices()[0], sample_device());
}

#[test]
fn should_not_allow_to_add_recovery_phrase_with_credential_id() {
    let mut anchor = Anchor::new(ANCHOR_NUMBER, 0);
    let device = Device {
        key_type: KeyType::SeedPhrase,
        credential_id: Some(ByteBuf::from(vec![1, 2, 3])),
        ..sample_device()
    };

    let result = anchor.add_device(device);

    assert!(matches!(
        result,
        Err(AnchorError::RecoveryPhraseCredentialIdMismatch)
    ));
}

#[test]
fn should_not_allow_to_modify_recovery_phrase_to_add_credential_id() {
    let mut anchor = Anchor::new(ANCHOR_NUMBER, 0);
    let mut device = Device {
        key_type: KeyType::SeedPhrase,
        credential_id: None,
        ..sample_device()
    };
    anchor.add_device(device.clone()).unwrap();
    device.credential_id = Some(ByteBuf::from(vec![1, 2, 3]));

    let result = anchor.modify_device(&device.pubkey.clone(), device);

    assert!(matches!(
        result,
        Err(AnchorError::RecoveryPhraseCredentialIdMismatch)
    ));
}

#[test]
fn should_update_timestamp() {
    let mut anchor = Anchor::new(ANCHOR_NUMBER, 0);
    let device = sample_device();
    const TIMESTAMP: Timestamp = 7896546556;
    anchor.add_device(device.clone()).unwrap();

    anchor
        .set_device_usage_timestamp(&device.pubkey, TIMESTAMP)
        .unwrap();

    assert_eq!(
        anchor.device(&device.pubkey).unwrap().last_usage_timestamp,
        Some(TIMESTAMP)
    );
}

/// Tests that `apply_data` actually applies all the writeable fields.
#[test]
fn should_apply_all_fields() {
    let mut metadata = HashMap::new();
    metadata.insert(
        "entry1".to_string(),
        MetadataEntry::String("bar".to_string()),
    );
    metadata.insert(
        "entry2".to_string(),
        MetadataEntry::Bytes(ByteBuf::from("foo")),
    );
    metadata.insert("entry3".to_string(), MetadataEntry::Map(metadata.clone()));

    let device_data = DeviceData {
        pubkey: ByteBuf::from("some different public key"),
        alias: "some different alias".to_string(),
        credential_id: Some(ByteBuf::from("some different credential id")),
        aaguid: None,
        purpose: Purpose::Recovery,
        key_type: KeyType::CrossPlatform,
        protection: DeviceProtection::Protected,
        origin: Some("https://some.other.origin".to_string()),
        metadata: Some(metadata.clone()),
    };
    let mut device = sample_device();
    device.apply_device_data(device_data.clone());

    assert_eq!(DeviceData::from(device), device_data);
}

/// Tests that the reserved metadata keys are not allowed to be written to.
#[test]
fn should_not_allow_reserved_metadata_key() {
    const RESERVED_KEYS: [&str; 9] = [
        "pubkey",
        "alias",
        "credential_id",
        "purpose",
        "key_type",
        "protection",
        "origin",
        "last_usage_timestamp",
        "metadata",
    ];

    let mut anchor = Anchor::new(ANCHOR_NUMBER, 0);
    for key in RESERVED_KEYS {
        let mut device = sample_device();
        device.metadata = Some(HashMap::from([(
            key.to_string(),
            MetadataEntry::String("some value".to_string()),
        )]));

        let result = anchor.add_device(device);

        assert!(matches!(
            result,
            Err(AnchorError::ReservedMetadataKey { .. })
        ));
    }
}

#[test]
fn should_add_openid_credential() {
    let mut anchor = Anchor::new(ANCHOR_NUMBER, 0);
    let openid_credential_0 = openid_credential(0);
    let openid_credential_1 = openid_credential(1);

    // Check if OpenID credential is added
    assert_eq!(
        anchor.add_openid_credential(openid_credential_0.clone()),
        Ok(())
    );
    assert_eq!(anchor.openid_credentials, vec![openid_credential_0.clone()]);

    // Check if a different OpenID credential is added
    assert_eq!(
        anchor.add_openid_credential(openid_credential_1.clone()),
        Ok(())
    );
    assert_eq!(
        anchor.openid_credentials,
        vec![openid_credential_0.clone(), openid_credential_1]
    );

    // Check if an already registered OpenID credential results in an error
    assert_eq!(
        anchor.add_openid_credential(openid_credential_0.clone()),
        Err(AnchorError::OpenIdCredentialAlreadyRegistered)
    );
}

#[test]
fn should_remove_openid_credential() {
    let mut anchor = Anchor::new(ANCHOR_NUMBER, 0);
    let openid_credential_0 = openid_credential(0);
    let openid_credential_1 = openid_credential(1);

    // Check if correct OpenID credential is removed
    anchor
        .add_openid_credential(openid_credential_0.clone())
        .unwrap();
    anchor
        .add_openid_credential(openid_credential_1.clone())
        .unwrap();
    assert_eq!(
        anchor.remove_openid_credential(&openid_credential_1.key()),
        Ok(())
    );
    assert_eq!(anchor.openid_credentials, vec![openid_credential_0.clone()]);

    // Check if removing a non-existent OpenID credential results in an error
    assert_eq!(
        anchor.remove_openid_credential(&openid_credential_1.key()),
        Err(AnchorError::OpenIdCredentialNotFound)
    );
}

#[test]
fn should_update_openid_credential() {
    let mut anchor = Anchor::new(ANCHOR_NUMBER, 0);
    let openid_credential_0 = openid_credential(0);
    let openid_credential_1 = openid_credential(1);
    let mut openid_credential_1_updated = openid_credential_1.clone();
    openid_credential_1_updated.metadata = HashMap::from([(
        "name".to_string(),
        MetadataEntryV2::String("Updated Name".to_string()),
    )]);
    let openid_credential_2 = openid_credential(2);

    // Check if correct OpenID credential is updated
    anchor
        .add_openid_credential(openid_credential_0.clone())
        .unwrap();
    anchor
        .add_openid_credential(openid_credential_1.clone())
        .unwrap();
    assert_eq!(
        anchor.update_openid_credential(openid_credential_1_updated.clone()),
        Ok(())
    );
    assert_eq!(
        anchor.openid_credentials,
        vec![openid_credential_0.clone(), openid_credential_1_updated]
    );

    // Check if updating a non-existent OpenID credential results in an error
    assert_eq!(
        anchor.update_openid_credential(openid_credential_2),
        Err(AnchorError::OpenIdCredentialNotFound)
    );
}

#[test]
fn should_enforce_max_number_of_openid_credentials() {
    let mut anchor = Anchor::new(ANCHOR_NUMBER, 0);
    for i in 0..100 {
        anchor.add_openid_credential(openid_credential(i)).unwrap();
    }

    let result = anchor.add_openid_credential(openid_credential(101));
    println!("{result:?}");

    assert!(matches!(
        result,
        Err(AnchorError::TooManyOpenIdCredentials { .. })
    ));
    assert_eq!(anchor.openid_credentials().len(), 100);
}

fn sample_device() -> Device {
    Device {
        pubkey: ByteBuf::from("public key of some sample device"),
        alias: "Test alias".to_string(),
        credential_id: Some(ByteBuf::from("credential id of some sample device")),
        aaguid: None,
        purpose: Purpose::Authentication,
        key_type: KeyType::Platform,
        protection: DeviceProtection::Unprotected,
        origin: Some("https://fooo.bar".to_string()),
        last_usage_timestamp: Some(465789),
        created_at_ns: None,
        metadata: None,
    }
}

fn device(n: u8) -> Device {
    Device {
        pubkey: ByteBuf::from([n; 100]),
        alias: format!("test alias {n}"),
        credential_id: Some(ByteBuf::from([n; 64])),
        aaguid: None,
        purpose: Purpose::Authentication,
        key_type: KeyType::Platform,
        protection: DeviceProtection::Unprotected,
        origin: Some(format!("https://foo{n}.bar")),
        last_usage_timestamp: Some(n as u64),
        created_at_ns: None,
        metadata: None,
    }
}

/// Device with variable fields size of 512 bytes.
fn large_device(n: u8) -> Device {
    Device {
        pubkey: ByteBuf::from(vec![n; 300]),
        alias: "alias12chars".to_string(),
        credential_id: Some(ByteBuf::from(vec![n; 200])),
        aaguid: None,
        purpose: Purpose::Authentication,
        key_type: KeyType::Unknown,
        protection: DeviceProtection::Unprotected,
        origin: Some("https://rdmx6-jaaaa-aaaaa-aaadq-cai.foobar.icp0.io".to_string()),
        last_usage_timestamp: Some(12345679),
        created_at_ns: None,
        metadata: Some(HashMap::from([(
            "key".to_string(),
            MetadataEntry::String("a".repeat(40)),
        )])),
    }
}

fn recovery_phrase(n: u8, protection: DeviceProtection) -> Device {
    Device {
        pubkey: ByteBuf::from(vec![n; 96]),
        alias: format!("recovery phrase {n}"),
        credential_id: None,
        aaguid: None,
        purpose: Purpose::Recovery,
        key_type: KeyType::SeedPhrase,
        protection,
        origin: None,
        last_usage_timestamp: None,
        created_at_ns: None,
        metadata: None,
    }
}

fn openid_credential(n: u8) -> OpenIdCredential {
    OpenIdCredential {
        iss: "https://example.com".into(),
        sub: n.to_string(),
        aud: "example-aud".into(),
        last_usage_timestamp: Some(n.into()),
        created_at_ns: None,
        metadata: HashMap::default(),
        sso_domain: None,
        sso_name: None,
        stable_id: None,
    }
}

pub fn test_caller() -> Principal {
    Principal::self_authenticating(TEST_CALLER_PUBKEY)
}

#[cfg(test)]
mod from_conversion_tests {
    use super::*;
    use crate::storage::storable::anchor::StorableAnchor;
    use crate::storage::storable::fixed_anchor::StorableFixedAnchor;
    use crate::storage::storable::passkey_credential::StorablePasskeyCredential;
    use crate::storage::storable::recovery_key::StorableRecoveryKey;
    use crate::storage::storable::special_device_migration::SpecialDeviceMigration;
    use pretty_assertions::assert_eq;
    use serde_bytes::ByteBuf;

    /// Verifies that devices with authentication purpose and credential ID are correctly
    /// converted to StorablePasskeyCredential with all fields mapped properly.
    #[test]
    fn should_convert_passkey_credentials_with_authentication_purpose() {
        let mut anchor = Anchor::new(ANCHOR_NUMBER, 123456789);
        let passkey_device = Device {
            pubkey: ByteBuf::from(vec![1, 2, 3]),
            alias: "My Passkey".to_string(),
            credential_id: Some(ByteBuf::from(vec![4, 5, 6])),
            aaguid: Some([7u8; 16]),
            purpose: Purpose::Authentication,
            key_type: KeyType::Platform,
            protection: DeviceProtection::Unprotected,
            origin: Some("https://id.ai".to_string()),
            last_usage_timestamp: Some(987654321),
            created_at_ns: None,
            metadata: None,
        };
        anchor.add_device(passkey_device.clone()).unwrap();

        let (fixed, storable): (StorableFixedAnchor, StorableAnchor) = anchor.into();

        let mut passkeys = storable.passkey_credentials.unwrap();
        assert_eq!(passkeys.len(), 1);

        let StorablePasskeyCredential {
            pubkey,
            credential_id,
            origin,
            created_at_ns,
            last_usage_timestamp_ns,
            alias,
            aaguid,
            special_device_migration,
        } = passkeys.remove(0);

        assert_eq!(pubkey, vec![1, 2, 3]);
        assert_eq!(credential_id, vec![4, 5, 6]);
        assert_eq!(alias, Some("My Passkey".to_string()));
        assert_eq!(origin, "https://id.ai");
        assert_eq!(last_usage_timestamp_ns, Some(987654321));
        assert_eq!(aaguid, Some(vec![7u8; 16]));
        assert_eq!(created_at_ns, None);
        assert_eq!(special_device_migration, None);

        assert_eq!(fixed.devices.len(), 1);
    }

    /// Verifies that passkey devices with recovery purpose are added to the passkey_credentials
    /// list and placed at the end (after authentication passkeys).
    #[test]
    fn should_convert_passkey_credentials_with_recovery_purpose() {
        let mut anchor = Anchor::new(ANCHOR_NUMBER, 123456789);
        let recovery_passkey = Device {
            pubkey: ByteBuf::from(vec![10, 11, 12]),
            alias: "Recovery Passkey".to_string(),
            credential_id: Some(ByteBuf::from(vec![13, 14, 15])),
            aaguid: None,
            purpose: Purpose::Recovery,
            key_type: KeyType::CrossPlatform,
            protection: DeviceProtection::Unprotected,
            origin: Some("https://identity.ic0.app".to_string()),
            last_usage_timestamp: Some(111111111),
            created_at_ns: None,
            metadata: None,
        };
        anchor.add_device(recovery_passkey.clone()).unwrap();

        let (_fixed, storable): (StorableFixedAnchor, StorableAnchor) = anchor.into();

        let mut passkeys = storable.passkey_credentials.unwrap();

        // Recovery passkeys should still be in passkey_credentials list (at the end),
        // not in the list of recovery *keys* (unlike, e.g., recovery phrases).
        assert_eq!(passkeys.len(), 1);

        let StorablePasskeyCredential {
            pubkey,
            credential_id,
            origin,
            created_at_ns,
            last_usage_timestamp_ns,
            alias,
            aaguid,
            special_device_migration,
        } = passkeys.remove(0);

        assert_eq!(pubkey, vec![10, 11, 12]);
        assert_eq!(credential_id, vec![13, 14, 15]);
        assert_eq!(&origin, "https://identity.ic0.app");
        assert_eq!(created_at_ns, None);
        assert_eq!(last_usage_timestamp_ns, Some(111111111));
        assert_eq!(alias, Some("Recovery Passkey".to_string()));
        assert_eq!(aaguid, None);
        assert_eq!(
            special_device_migration,
            Some(SpecialDeviceMigration {
                credential_id: Some(vec![13, 14, 15]),
                purpose: Purpose::Recovery.into(),
                key_type: KeyType::CrossPlatform.into(),
                origin: Some("https://identity.ic0.app".to_string()),
            })
        );
    }

    /// Verifies that seed phrase devices are converted to StorableRecoveryKey and excluded
    /// from the passkey_credentials list.
    #[test]
    fn should_convert_recovery_keys_from_seed_phrase() {
        let mut anchor = Anchor::new(ANCHOR_NUMBER, 123456789);
        let seed_phrase = Device {
            pubkey: ByteBuf::from(vec![20, 21, 22]),
            alias: "Recovery Phrase".to_string(),
            credential_id: None,
            aaguid: None,
            purpose: Purpose::Recovery,
            key_type: KeyType::SeedPhrase,
            protection: DeviceProtection::Unprotected,
            origin: None,
            last_usage_timestamp: Some(222222222),
            created_at_ns: None,
            metadata: None,
        };
        anchor.add_device(seed_phrase.clone()).unwrap();

        let (_fixed, storable): (StorableFixedAnchor, StorableAnchor) = anchor.into();

        let recovery_keys = storable.recovery_keys.unwrap();
        assert_eq!(recovery_keys.len(), 1);
        assert_eq!(recovery_keys[0].pubkey, vec![20, 21, 22]);
        assert_eq!(recovery_keys[0].last_usage_timestamp_ns, Some(222222222));
        assert_eq!(recovery_keys[0].is_protected, None);
        assert_eq!(recovery_keys[0].created_at_ns, None);

        // Passkey credentials should not include seed phrases
        let passkeys = storable.passkey_credentials.unwrap();
        assert_eq!(passkeys.len(), 0);
    }

    /// Verifies that DeviceProtection::Protected is correctly converted to is_protected: Some(true)
    /// in the StorableRecoveryKey.
    #[test]
    fn should_convert_protected_recovery_key() {
        let mut anchor = Anchor::new(ANCHOR_NUMBER, 123456789);
        let protected_seed = Device {
            pubkey: ByteBuf::from(vec![30, 31, 32]),
            alias: "Protected Recovery".to_string(),
            credential_id: None,
            aaguid: None,
            purpose: Purpose::Recovery,
            key_type: KeyType::SeedPhrase,
            protection: DeviceProtection::Protected,
            origin: None,
            last_usage_timestamp: Some(333333333),
            created_at_ns: None,
            metadata: None,
        };
        anchor.add_device(protected_seed.clone()).unwrap();

        let (_fixed, storable): (StorableFixedAnchor, StorableAnchor) = anchor.into();

        let recovery_keys = storable.recovery_keys.unwrap();
        assert_eq!(recovery_keys.len(), 1);
        assert_eq!(recovery_keys[0].is_protected, Some(true));
    }

    /// Verifies that empty device aliases are converted to None in StorablePasskeyCredential
    /// rather than Some("").
    #[test]
    fn should_handle_empty_alias() {
        let mut anchor = Anchor::new(ANCHOR_NUMBER, 123456789);
        let device_empty_alias = Device {
            pubkey: ByteBuf::from(vec![40, 41, 42]),
            alias: "".to_string(),
            credential_id: Some(ByteBuf::from(vec![43, 44, 45])),
            aaguid: None,
            purpose: Purpose::Authentication,
            key_type: KeyType::Platform,
            protection: DeviceProtection::Unprotected,
            origin: Some("https://identity.ic0.app".to_string()),
            last_usage_timestamp: None,
            created_at_ns: None,
            metadata: None,
        };
        anchor.add_device(device_empty_alias.clone()).unwrap();

        let (_fixed, storable): (StorableFixedAnchor, StorableAnchor) = anchor.into();

        let passkeys = storable.passkey_credentials.unwrap();
        assert_eq!(passkeys.len(), 1);
        assert_eq!(passkeys[0].alias, None);
    }

    /// Verifies that passkeys without an origin default to "https://identity.ic0.app" for
    /// backward compatibility with legacy devices.
    #[test]
    fn should_use_default_origin_for_passkeys_without_origin() {
        let mut anchor = Anchor::new(ANCHOR_NUMBER, 123456789);
        let device_no_origin = Device {
            pubkey: ByteBuf::from(vec![50, 51, 52]),
            alias: "Old Device".to_string(),
            credential_id: Some(ByteBuf::from(vec![53, 54, 55])),
            aaguid: None,
            purpose: Purpose::Authentication,
            key_type: KeyType::Platform,
            protection: DeviceProtection::Unprotected,
            origin: None, // No origin specified
            last_usage_timestamp: Some(444444444),
            created_at_ns: None,
            metadata: None,
        };
        anchor.add_device(device_no_origin.clone()).unwrap();

        let (_fixed, storable): (StorableFixedAnchor, StorableAnchor) = anchor.into();

        let passkeys = storable.passkey_credentials.unwrap();
        assert_eq!(passkeys.len(), 1);
        // Should default to II_LEGACY_ORIGIN
        assert_eq!(passkeys[0].origin, "https://identity.ic0.app");
    }

    /// Verifies correct conversion when an anchor contains multiple device types:
    /// authentication passkeys, recovery passkeys, and seed phrases. Tests proper ordering
    /// and separation into passkey_credentials and recovery_keys.
    #[test]
    fn should_convert_mixed_device_types() {
        let mut anchor = Anchor::new(ANCHOR_NUMBER, 123456789);

        // Add an authentication passkey
        let auth_passkey = Device {
            pubkey: ByteBuf::from(vec![60, 61, 62]),
            alias: "Auth Passkey".to_string(),
            credential_id: Some(ByteBuf::from(vec![63, 64, 65])),
            aaguid: Some([1u8; 16]),
            purpose: Purpose::Authentication,
            key_type: KeyType::Platform,
            protection: DeviceProtection::Unprotected,
            origin: Some("https://identity.ic0.app".to_string()),
            last_usage_timestamp: Some(100),
            created_at_ns: None,
            metadata: None,
        };
        anchor.add_device(auth_passkey).unwrap();

        // Add a recovery passkey
        let recovery_passkey = Device {
            pubkey: ByteBuf::from(vec![70, 71, 72]),
            alias: "Recovery Device".to_string(),
            credential_id: Some(ByteBuf::from(vec![73, 74, 75])),
            aaguid: None,
            purpose: Purpose::Recovery,
            key_type: KeyType::CrossPlatform,
            protection: DeviceProtection::Unprotected,
            origin: Some("https://identity.ic0.app".to_string()),
            last_usage_timestamp: Some(200),
            created_at_ns: None,
            metadata: None,
        };
        anchor.add_device(recovery_passkey).unwrap();

        // Add a seed phrase
        let seed_phrase = Device {
            pubkey: ByteBuf::from(vec![80, 81, 82]),
            alias: "Seed Phrase".to_string(),
            credential_id: None,
            aaguid: None,
            purpose: Purpose::Recovery,
            key_type: KeyType::SeedPhrase,
            protection: DeviceProtection::Protected,
            origin: None,
            last_usage_timestamp: Some(300),
            created_at_ns: None,
            metadata: None,
        };
        anchor.add_device(seed_phrase).unwrap();

        let (_fixed, storable): (StorableFixedAnchor, StorableAnchor) = anchor.into();

        // Check passkey credentials: auth passkey first, then recovery passkey
        let passkeys = storable.passkey_credentials.unwrap();
        assert_eq!(passkeys.len(), 2);
        assert_eq!(passkeys[0].pubkey, vec![60, 61, 62]); // Auth passkey
        assert_eq!(passkeys[1].pubkey, vec![70, 71, 72]); // Recovery passkey (at the end)

        // Check recovery keys
        let recovery_keys = storable.recovery_keys.unwrap();
        assert_eq!(recovery_keys.len(), 1);
        assert_eq!(recovery_keys[0].pubkey, vec![80, 81, 82]);
        assert_eq!(recovery_keys[0].is_protected, Some(true));
    }

    /// Verifies that OpenID credentials are properly converted and preserved during the
    /// Anchor to StorableAnchor transformation.
    #[test]
    fn should_convert_openid_credentials() {
        let mut anchor = Anchor::new(ANCHOR_NUMBER, 123456789);
        let openid = openid_credential(5);
        anchor.add_openid_credential(openid.clone()).unwrap();

        let (_fixed, storable): (StorableFixedAnchor, StorableAnchor) = anchor.into();

        assert_eq!(storable.openid_credentials.len(), 1);
        assert_eq!(storable.openid_credentials[0].iss, "https://example.com");
        assert_eq!(storable.openid_credentials[0].sub, "5");
    }

    /// Verifies that StorableFixedAnchor correctly preserves the original devices vector,
    /// identity metadata, and created_at timestamp.
    #[test]
    fn should_preserve_fixed_anchor_fields() {
        let mut anchor = Anchor::new(ANCHOR_NUMBER, 123456789);
        let device = sample_device();
        anchor.add_device(device.clone()).unwrap();

        let metadata = HashMap::from([(
            "key1".to_string(),
            MetadataEntry::String("value1".to_string()),
        )]);
        anchor.replace_identity_metadata(metadata.clone()).unwrap();

        let (fixed, _storable): (StorableFixedAnchor, StorableAnchor) = anchor.into();

        assert_eq!(fixed.devices.len(), 1);
        assert_eq!(fixed.devices[0], device);
        assert_eq!(fixed.metadata, Some(metadata));
        assert_eq!(fixed.created_at, Some(123456789));
    }

    /// Verifies that the anchor name and created_at_ns fields are correctly set in
    /// StorableAnchor during conversion.
    #[test]
    fn should_set_name_and_created_at_in_storable_anchor() {
        let mut anchor = Anchor::new(ANCHOR_NUMBER, 123456789);
        anchor.set_name(Some("My Identity".to_string())).unwrap();

        let (_fixed, storable): (StorableFixedAnchor, StorableAnchor) = anchor.into();

        assert_eq!(storable.name, Some("My Identity".to_string()));
        assert_eq!(storable.created_at_ns, Some(123456789));
    }

    /// Verifies that BrowserStorageKey devices without credential_id are migrated to
    /// passkey_credentials with special migration metadata.
    #[test]
    fn should_handle_browser_storage_key_without_credential_id() {
        let mut anchor = Anchor::new(ANCHOR_NUMBER, 123456789);
        let device = Device {
            pubkey: ByteBuf::from(vec![100, 101, 102]),
            alias: "Browser Storage".to_string(),
            credential_id: None,
            aaguid: None,
            purpose: Purpose::Authentication,
            key_type: KeyType::BrowserStorageKey,
            protection: DeviceProtection::Unprotected,
            origin: Some("https://id.ai".to_string()),
            last_usage_timestamp: Some(123456789),
            created_at_ns: None,
            metadata: None,
        };
        anchor.add_device(device.clone()).unwrap();

        let (_fixed, storable): (StorableFixedAnchor, StorableAnchor) = anchor.into();

        // Should be migrated as passkey with special migration metadata
        let recovery_keys = storable.recovery_keys.unwrap();
        assert_eq!(recovery_keys.len(), 0);

        let passkeys = storable.passkey_credentials.unwrap();
        assert_eq!(passkeys.len(), 1);
        assert_eq!(
            passkeys[0].special_device_migration,
            Some(SpecialDeviceMigration {
                credential_id: None,
                purpose: Purpose::Authentication.into(),
                key_type: KeyType::BrowserStorageKey.into(),
                origin: Some("https://id.ai".to_string()),
            })
        );
        assert_eq!(passkeys[0].credential_id, vec![0xde, 0xad, 0xbe, 0xef]);
    }

    /// Tests that passkey devices with unknown key type but having a credential_id are
    /// treated as normal passkeys during migration (regardless of the purpose).
    #[test]
    fn should_handle_unknown_key_type_with_credential_id() {
        let mut anchor = Anchor::new(ANCHOR_NUMBER, 123456789);

        for purpose in [Purpose::Authentication, Purpose::Recovery] {
            // Device with unknown key type but has credential_id
            let device = Device {
                pubkey: ByteBuf::from(vec![80, 81, 82, purpose.clone() as u8]),
                alias: "Unknown Key Type Device".to_string(),
                credential_id: Some(ByteBuf::from(vec![83, 84, 85])),
                aaguid: None,
                purpose,
                key_type: KeyType::Unknown,
                protection: DeviceProtection::Unprotected,
                origin: Some("https://id.ai".to_string()),
                last_usage_timestamp: Some(123456789),
                created_at_ns: None,
                metadata: None,
            };
            anchor.add_device(device.clone()).unwrap();
        }

        let (_fixed, storable): (StorableFixedAnchor, StorableAnchor) = anchor.into();

        // Device with unknown key type but has credential_id is migrated as passkey.
        let passkeys = storable.passkey_credentials.unwrap();
        assert_eq!(
            passkeys,
            vec![
                StorablePasskeyCredential {
                    pubkey: vec![80, 81, 82, Purpose::Authentication as u8],
                    credential_id: vec![83, 84, 85],
                    origin: "https://id.ai".to_string(),
                    created_at_ns: None,
                    last_usage_timestamp_ns: Some(123456789),
                    alias: Some("Unknown Key Type Device".to_string()),
                    aaguid: None,
                    // Happy case, therefore no special migration data.
                    special_device_migration: None,
                },
                StorablePasskeyCredential {
                    pubkey: vec![80, 81, 82, Purpose::Recovery as u8],
                    credential_id: vec![83, 84, 85],
                    origin: "https://id.ai".to_string(),
                    created_at_ns: None,
                    last_usage_timestamp_ns: Some(123456789),
                    alias: Some("Unknown Key Type Device".to_string()),
                    aaguid: None,
                    // Special case (recovery passkey); device migration data should be persisted.
                    special_device_migration: Some(SpecialDeviceMigration {
                        credential_id: Some(vec![83, 84, 85]),
                        purpose: Purpose::Recovery.into(),
                        key_type: KeyType::Unknown.into(),
                        origin: Some("https://id.ai".to_string()),
                    }),
                }
            ]
        );

        let recovery_keys = storable.recovery_keys.unwrap();
        assert_eq!(recovery_keys, vec![]);
    }

    /// Verifies that devices without a credential_id and not marked as seed phrase are included
    /// in the recovery_keys list.
    #[test]
    fn should_handle_devices_without_credential_id() {
        let mut anchor = Anchor::new(ANCHOR_NUMBER, 123456789);

        // Device without credential_id (not a passkey, but also not a proper seed phrase)
        let device = Device {
            pubkey: ByteBuf::from(vec![90, 91, 92]),
            alias: "Unknown Device".to_string(),
            credential_id: None,
            aaguid: None,
            purpose: Purpose::Authentication,
            key_type: KeyType::Unknown,
            protection: DeviceProtection::Unprotected,
            origin: Some("https://id.ai".to_string()),
            last_usage_timestamp: Some(123456789),
            created_at_ns: None,
            metadata: None,
        };
        anchor.add_device(device.clone()).unwrap();

        let (_fixed, storable): (StorableFixedAnchor, StorableAnchor) = anchor.into();

        // Device without credential_id is migrated as recovery phrase, so no passkeys are expected.
        let passkeys = storable.passkey_credentials.unwrap();
        assert_eq!(passkeys, vec![]);

        let recovery_keys = storable.recovery_keys.unwrap();
        assert_eq!(
            recovery_keys,
            vec![StorableRecoveryKey {
                pubkey: vec![90, 91, 92],
                created_at_ns: None,
                last_usage_timestamp_ns: Some(123456789),
                is_protected: None,
                special_device_migration: Some(SpecialDeviceMigration {
                    credential_id: None,
                    purpose: Purpose::Authentication.into(),
                    key_type: KeyType::Unknown.into(),
                    origin: Some("https://id.ai".to_string()),
                })
            }]
        );
    }

    /// Verifies that an empty anchor (with no devices) converts to empty passkey_credentials
    /// and recovery_keys vectors.
    #[test]
    fn should_handle_anchor_with_no_devices() {
        let anchor = Anchor::new(ANCHOR_NUMBER, 123456789);

        let (_fixed, storable): (StorableFixedAnchor, StorableAnchor) = anchor.into();

        let passkeys = storable.passkey_credentials.unwrap();
        assert_eq!(passkeys.len(), 0);

        let recovery_keys = storable.recovery_keys.unwrap();
        assert_eq!(recovery_keys.len(), 0);
    }
}

#[cfg(test)]
mod mirror_verified_email_tests {
    use super::*;
    use crate::email_inbound::MAX_VERIFIED_EMAILS_PER_ANCHOR;
    use internet_identity_interface::internet_identity::types::verified_email::VerifiedEmail;

    #[test]
    fn appends_new_address() {
        let mut anchor = Anchor::new(ANCHOR_NUMBER, 0);

        assert!(anchor.mirror_verified_email_from_oidc("user@example.com", false, 100));

        let entries: Vec<&VerifiedEmail> = anchor.verified_emails.iter().collect();
        assert_eq!(entries.len(), 1);
        assert_eq!(entries[0].address, "user@example.com");
        assert_eq!(entries[0].verified_at, 100);
    }

    #[test]
    fn lowercases_address_on_append() {
        let mut anchor = Anchor::new(ANCHOR_NUMBER, 0);

        assert!(anchor.mirror_verified_email_from_oidc("User@Example.COM", false, 100));

        assert_eq!(anchor.verified_emails[0].address, "user@example.com");
    }

    #[test]
    fn skips_duplicate_case_insensitive_and_preserves_existing_timestamp() {
        let mut anchor = Anchor::new(ANCHOR_NUMBER, 0);
        anchor.verified_emails.push(VerifiedEmail {
            address: "user@example.com".to_string(),
            verified_at: 50,
            is_private_relay: None,
        });

        assert!(!anchor.mirror_verified_email_from_oidc("USER@EXAMPLE.com", false, 999));

        assert_eq!(anchor.verified_emails.len(), 1);
        assert_eq!(
            anchor.verified_emails[0].verified_at, 50,
            "OIDC re-link must not refresh an existing entry's verified_at",
        );
    }

    #[test]
    fn skips_when_cap_reached() {
        let cap = usize::from(MAX_VERIFIED_EMAILS_PER_ANCHOR);
        let mut anchor = Anchor::new(ANCHOR_NUMBER, 0);
        for i in 0..cap {
            anchor.verified_emails.push(VerifiedEmail {
                address: format!("user{i}@example.com"),
                verified_at: i as u64,
                is_private_relay: None,
            });
        }

        assert!(!anchor.mirror_verified_email_from_oidc("new@example.com", false, 999));

        assert_eq!(
            anchor.verified_emails.len(),
            cap,
            "cap must hold; OIDC mirror must not exceed it",
        );
        assert!(anchor
            .verified_emails
            .iter()
            .all(|e| e.address != "new@example.com"));
    }
}

mod browser_tests {
    use super::*;
    use crate::browser_key::test_keys::{claim_token, public_key, signing_key};
    use crate::notifications::installed_app::{
        NotificationApp, NotificationAppId, NotificationAppRef,
    };
    use crate::storage::anchor::{
        ApplicationNotAllowed, BrowserError, InboxNotification, InboxNotificationKind, MAX_BROWSERS,
    };
    use internet_identity_interface::internet_identity::types::{
        ApplicationNumber, BrowserBrand, BrowserDescription, BrowserId, FormFactor,
        NotificationAppInfo, NotificationAppStatus, OperatingSystem, PublicKey,
    };

    fn anchor() -> Anchor {
        Anchor::new(10_000, 0)
    }

    /// A description that differs by `label`, for tests that only need to tell entries
    /// apart. The label rides in `model`, the description's one free-text field.
    fn description(label: &str) -> BrowserDescription {
        BrowserDescription {
            brand: BrowserBrand::Chrome,
            os: OperatingSystem::Macos,
            form_factor: FormFactor::Desktop,
            model: Some(label.to_string()),
        }
    }

    fn browser_key(seed: u8) -> PublicKey {
        ByteBuf::from(vec![seed; 91])
    }

    /// What a browser presenting `browser_key(seed)` announces it will rotate to.
    fn successor_key(seed: u8) -> PublicKey {
        ByteBuf::from(vec![seed; 92])
    }

    /// One browser's keys in the order it presents them. A sign-in promotes the successor
    /// announced last time and announces a fresh one, so no key is ever presented twice.
    fn rotating_key(browser: u8, step: u8) -> PublicKey {
        let mut key = vec![browser; 91];
        key[0] = step;
        ByteBuf::from(key)
    }

    /// The one-shot principal a browser names when it mints an install URL.
    fn link_principal(seed: u8) -> Principal {
        Principal::self_authenticating([seed; 32])
    }

    /// An anchor holding the one registered browser an install starts from.
    fn anchor_with_browser() -> (Anchor, BrowserId) {
        let mut anchor = anchor();
        let (id, _) = anchor
            .resolve_browser(
                browser_key(1),
                successor_key(1),
                description("Safari on iPhone"),
                1_000,
            )
            .unwrap();
        (anchor, id)
    }

    /// A record as storage answers with one, with nothing registered: an app that has
    /// been opened and has not been given permission yet.
    fn record(app_id: NotificationAppId, last_used: Timestamp) -> NotificationApp {
        NotificationApp {
            id: app_id,
            principal: Principal::self_authenticating(vec![app_id as u8; 91]),
            created_at_ns: 1_000,
            last_used_ns: last_used,
            anchors: std::collections::BTreeSet::new(),
            webpush_subscription: None,
            pending_probe: None,
        }
    }

    #[test]
    fn a_pending_install_is_found_by_the_principal_it_names() {
        let (mut anchor, id) = anchor_with_browser();
        anchor.start_notification_app_link(id, link_principal(1), 5_000);

        assert_eq!(
            anchor.browser_awaiting_link(link_principal(1), 2_000),
            Some(id)
        );
    }

    #[test]
    fn a_pending_install_is_not_found_by_another_principal() {
        let (mut anchor, id) = anchor_with_browser();
        anchor.start_notification_app_link(id, link_principal(1), 5_000);

        assert_eq!(anchor.browser_awaiting_link(link_principal(2), 2_000), None);
    }

    #[test]
    fn a_pending_install_is_not_found_once_it_has_expired() {
        let (mut anchor, id) = anchor_with_browser();
        anchor.start_notification_app_link(id, link_principal(1), 5_000);

        assert_eq!(anchor.browser_awaiting_link(link_principal(1), 5_000), None);
        assert_eq!(anchor.browser_awaiting_link(link_principal(1), 5_001), None);
    }

    #[test]
    fn a_second_install_retires_the_principal_the_first_named() {
        let (mut anchor, id) = anchor_with_browser();
        anchor.start_notification_app_link(id, link_principal(1), 5_000);
        anchor.start_notification_app_link(id, link_principal(2), 6_000);

        assert_eq!(anchor.browser_awaiting_link(link_principal(1), 2_000), None);
        assert_eq!(
            anchor.browser_awaiting_link(link_principal(2), 2_000),
            Some(id)
        );
    }

    #[test]
    fn a_pending_install_points_at_no_app_yet() {
        let (mut anchor, id) = anchor_with_browser();
        anchor.start_notification_app_link(id, link_principal(1), 5_000);

        assert_eq!(
            anchor.notification_app(id).and_then(|app| app.linked_app()),
            None
        );
    }

    /// The install the user has not opened yet, which is neither an app nor nothing: the
    /// key is still spendable, so the only thing left to do is open it.
    #[test]
    fn a_live_pending_install_reads_as_awaiting_the_app() {
        let (mut anchor, id) = anchor_with_browser();
        anchor.start_notification_app_link(id, link_principal(1), 5_000);

        assert_eq!(
            anchor.notification_app_status(id, 4_999, |app_id| Some(record(app_id, 2_000))),
            NotificationAppStatus::AwaitingInstall(5_000)
        );
    }

    /// Past its expiry the app holding that key can never finish, and the URL on the
    /// Home Screen is frozen, so there is nothing to wait for.
    #[test]
    fn an_expired_pending_install_reads_as_no_app_at_all() {
        let (mut anchor, id) = anchor_with_browser();
        anchor.start_notification_app_link(id, link_principal(1), 5_000);

        assert_eq!(
            anchor.notification_app_status(id, 5_000, |app_id| Some(record(app_id, 2_000))),
            NotificationAppStatus::NoApp
        );
    }

    #[test]
    fn a_pending_install_has_no_delivery_to_switch() {
        let (mut anchor, id) = anchor_with_browser();
        anchor.start_notification_app_link(id, link_principal(1), 5_000);

        anchor.disable_notification_app(id);
        assert_eq!(
            anchor.browser_awaiting_link(link_principal(1), 2_000),
            Some(id)
        );
    }

    #[test]
    fn linking_points_the_browser_at_the_app_with_delivery_on() {
        let (mut anchor, id) = anchor_with_browser();
        anchor.start_notification_app_link(id, link_principal(1), 5_000);
        anchor.point_at_notification_app(id, 7);

        assert_eq!(
            anchor.notification_app(id),
            Some(&NotificationAppRef::Linked {
                app_id: 7,
                enabled: true,
                muted_applications: BTreeSet::new(),
            })
        );
    }

    #[test]
    fn linking_spends_the_pending_install() {
        let (mut anchor, id) = anchor_with_browser();
        anchor.start_notification_app_link(id, link_principal(1), 5_000);
        anchor.point_at_notification_app(id, 7);

        assert_eq!(anchor.browser_awaiting_link(link_principal(1), 2_000), None);
    }

    #[test]
    fn switching_an_app_off_drops_the_ones_no_longer_allowed() {
        let (mut anchor, id) = anchor_with_browser();
        anchor.point_at_notification_app(id, 7);
        for application_number in [1, 2] {
            assert_eq!(
                anchor.mute_application_on_notification_app(
                    7,
                    application_number,
                    &BTreeSet::from([1, 2])
                ),
                Ok(true)
            );
        }

        assert_eq!(
            anchor.mute_application_on_notification_app(7, 3, &BTreeSet::from([2, 3])),
            Ok(true)
        );

        assert_eq!(muted_applications(&anchor, id), BTreeSet::from([2, 3]));
    }

    #[test]
    fn an_app_that_is_not_allowed_is_not_switched_off() {
        let (mut anchor, id) = anchor_with_browser();
        anchor.point_at_notification_app(id, 7);
        assert_eq!(
            anchor.mute_application_on_notification_app(7, 1, &BTreeSet::from([1])),
            Ok(true)
        );

        assert_eq!(
            anchor.mute_application_on_notification_app(7, 2, &BTreeSet::new()),
            Err(ApplicationNotAllowed)
        );

        assert_eq!(muted_applications(&anchor, id), BTreeSet::from([1]));
    }

    /// The apps switched off on the install the browser `id` points at.
    fn muted_applications(anchor: &Anchor, id: BrowserId) -> BTreeSet<ApplicationNumber> {
        match anchor.notification_app(id) {
            Some(NotificationAppRef::Linked {
                muted_applications, ..
            }) => muted_applications.clone(),
            other => panic!("not pointing at an install: {other:?}"),
        }
    }

    /// A browser points at the record it was pointed at last, and lets go of the one it
    /// had: an entry carries one reference, so the record it left may now have no browser
    /// pointing at it at all.
    #[test]
    fn a_browser_points_at_one_app_at_a_time() {
        let (mut anchor, id) = anchor_with_browser();
        anchor.point_at_notification_app(id, 7);
        anchor.point_at_notification_app(id, 8);

        assert_eq!(
            anchor.notification_app(id).and_then(|app| app.linked_app()),
            Some(8)
        );
    }

    #[test]
    fn pointing_at_the_same_app_twice_leaves_it_pointed_there() {
        let (mut anchor, id) = anchor_with_browser();
        anchor.point_at_notification_app(id, 7);

        anchor.point_at_notification_app(id, 7);
        assert_eq!(
            anchor.notification_app(id).and_then(|app| app.linked_app()),
            Some(7)
        );
    }

    #[test]
    fn pointing_at_the_same_app_again_keeps_it_switched_off() {
        let (mut anchor, id) = anchor_with_browser();
        anchor.point_at_notification_app(id, 7);
        anchor.disable_notification_app(id);

        anchor.point_at_notification_app(id, 7);
        assert_eq!(
            anchor.notification_app(id),
            Some(&NotificationAppRef::Linked {
                app_id: 7,
                enabled: false,
                muted_applications: BTreeSet::new(),
            })
        );
    }

    #[test]
    fn pointing_at_another_app_starts_enabled() {
        let (mut anchor, id) = anchor_with_browser();
        anchor.point_at_notification_app(id, 7);
        anchor.disable_notification_app(id);

        anchor.point_at_notification_app(id, 8);
        assert_eq!(
            anchor.notification_app(id),
            Some(&NotificationAppRef::Linked {
                app_id: 8,
                enabled: true,
                muted_applications: BTreeSet::new(),
            })
        );
    }

    /// A browser key rotates on every sign-in, so the reference moves between this
    /// identity's entries without the user deciding anything. Their answer about the app
    /// moves with it, or signing in again would turn delivery back on unasked.
    #[test]
    fn moving_a_reference_between_browsers_keeps_it_switched_off() {
        let (mut anchor, first) = anchor_with_browser();
        let (second, _) = anchor
            .resolve_browser(
                browser_key(2),
                successor_key(2),
                description("Safari on iPhone"),
                2_000,
            )
            .unwrap();
        anchor.point_at_notification_app(first, 7);
        anchor.disable_notification_app(first);

        anchor.point_at_notification_app(second, 7);

        assert_eq!(
            anchor.notification_app(second),
            Some(&NotificationAppRef::Linked {
                app_id: 7,
                enabled: false,
                muted_applications: BTreeSet::new(),
            })
        );
    }

    /// Nobody to carry an answer from, and every caller that points an entry at an app
    /// is the user asking for that app, so it starts delivering.
    #[test]
    fn pointing_at_an_app_this_identity_has_never_had_starts_it_on() {
        let (mut anchor, id) = anchor_with_browser();

        anchor.point_at_notification_app(id, 7);

        assert_eq!(
            anchor.notification_app(id),
            Some(&NotificationAppRef::Linked {
                app_id: 7,
                enabled: true,
                muted_applications: BTreeSet::new(),
            })
        );
    }

    #[test]
    fn pointing_a_second_browser_at_one_app_takes_it_off_the_first() {
        let (mut anchor, first) = anchor_with_browser();
        let (second, _) = anchor
            .resolve_browser(
                browser_key(2),
                successor_key(2),
                description("Safari on iPhone"),
                2_000,
            )
            .unwrap();
        anchor.point_at_notification_app(first, 7);

        anchor.point_at_notification_app(second, 7);
        assert_eq!(anchor.notification_app(first), None);
        assert_eq!(
            anchor
                .notification_app(second)
                .and_then(|app| app.linked_app()),
            Some(7)
        );
        assert_eq!(anchor.browser_pointing_at_notification_app(7), Some(second));
    }

    #[test]
    fn taking_an_app_off_an_entry_keeps_what_it_has_waiting() {
        let mut anchor = anchor();
        let (first, _) = anchor
            .resolve_browser(
                browser_key(1),
                successor_key(1),
                description("Safari on iPhone"),
                1_000,
            )
            .unwrap();
        let (second, _) = anchor
            .resolve_browser(
                browser_key(2),
                successor_key(2),
                description("Safari on iPhone"),
                2_000,
            )
            .unwrap();
        anchor.point_at_notification_app(first, 7);
        anchor
            .notifications_for_browser_mut(first)
            .expect("a listed browser")
            .push(InboxNotification {
                inbox_notification_id: 0,
                kind: InboxNotificationKind::App {
                    account_principal: Principal::from_slice(&[9; 10]),
                },
                sender: Principal::from_slice(&[7; 10]),
                notification_id: 1,
                expires_at_ns: u64::MAX,
            });

        anchor.point_at_notification_app(second, 7);

        assert_eq!(anchor.notifications_for_browser(first).len(), 1);
    }

    /// A browser entry still carrying the retired inbox, key 11, reads with that inbox
    /// skipped, so as an empty one, and is written back without it.
    #[test]
    fn a_browser_stored_with_the_retired_inbox_reads_as_empty_and_is_rewritten_without_it() {
        use crate::storage::anchor::Browser;
        use crate::storage::storable::browser::StorableBrowser;

        let mut anchor = anchor();
        let (id, _) = anchor
            .resolve_browser(
                browser_key(1),
                successor_key(1),
                description("Chrome on a Mac"),
                1_000,
            )
            .unwrap();
        let browser = anchor.browser(id).expect("a listed browser").clone();
        let mut current_bytes = Vec::new();
        minicbor::encode(StorableBrowser::from(browser), &mut current_bytes).expect("encoding it");

        // The same map with one entry more: key 11, holding one entry in the shape it had,
        // an app's notification for an account by number.
        let header = *current_bytes.first().expect("a map header");
        assert!(
            (0xa0..0xb7).contains(&header),
            "a map of fewer than 23 keys"
        );
        let mut retired_bytes = vec![header + 1];
        retired_bytes.extend_from_slice(current_bytes.get(1..).expect("the map's entries"));
        let mut encoder = minicbor::Encoder::new(&mut retired_bytes);
        encoder.u8(11).unwrap().array(1).unwrap().map(6).unwrap();
        encoder.u8(0).unwrap().u64(1).unwrap();
        encoder.u8(6).unwrap().u64(0).unwrap();
        encoder.u8(1).unwrap().bytes(&[7; 10]).unwrap();
        encoder.u8(2).unwrap().u64(1).unwrap();
        encoder.u8(3).unwrap().u64(u64::MAX).unwrap();
        encoder.u8(4).unwrap().u64(3).unwrap();

        let decoded_browser = Browser::from(
            minicbor::decode::<StorableBrowser>(&retired_bytes)
                .expect("decoding the retired shape"),
        );
        assert!(decoded_browser.notifications.is_empty());

        let mut rewritten_bytes = Vec::new();
        minicbor::encode(StorableBrowser::from(decoded_browser), &mut rewritten_bytes)
            .expect("encoding it");
        assert_eq!(rewritten_bytes, current_bytes);
    }

    #[test]
    fn repointing_a_browser_keeps_what_is_waiting() {
        let mut anchor = anchor();
        let (id, _) = anchor
            .resolve_browser(
                browser_key(1),
                successor_key(1),
                description("Safari on iPhone"),
                1_000,
            )
            .unwrap();
        anchor.point_at_notification_app(id, 7);
        anchor
            .notifications_for_browser_mut(id)
            .expect("a listed browser")
            .push(InboxNotification {
                inbox_notification_id: 0,
                kind: InboxNotificationKind::App {
                    account_principal: Principal::from_slice(&[9; 10]),
                },
                sender: Principal::from_slice(&[7; 10]),
                notification_id: 1,
                expires_at_ns: u64::MAX,
            });

        anchor.point_at_notification_app(id, 7);
        assert_eq!(anchor.notifications_for_browser(id).len(), 1);

        anchor.point_at_notification_app(id, 8);

        assert_eq!(anchor.notifications_for_browser(id).len(), 1);
    }

    /// A reference naming a record that is gone is no app this identity has. The record
    /// is the only evidence the app exists, so answering one without it would report a
    /// vanished app as an app last seen at the epoch.
    #[test]
    fn a_reference_whose_record_is_gone_reads_as_no_app() {
        let (mut anchor, id) = anchor_with_browser();
        anchor.point_at_notification_app(id, 7);

        assert_eq!(
            anchor.notification_app_status(id, 1_000, |app_id| Some(record(app_id, 2_000))),
            NotificationAppStatus::Linked(NotificationAppInfo {
                subscribed: false,
                enabled: true,
                last_seen_ns: 2_000,
            })
        );
        assert_eq!(
            anchor.notification_app_status(id, 1_000, |_| None),
            NotificationAppStatus::NoApp
        );
        // What is gone is the record. The reference stays, because the only thing that
        // creates one is a key the app itself spent.
        assert_eq!(
            anchor.notification_app(id).and_then(|app| app.linked_app()),
            Some(7)
        );
    }

    /// The identity's own view of its browsers answers what the browser's own read of
    /// the same entry does, a record that is gone included.
    #[test]
    fn a_browsers_entry_reads_as_no_app_where_the_record_is_gone() {
        let (mut anchor, id) = anchor_with_browser();
        anchor.point_at_notification_app(id, 7);

        assert_eq!(
            anchor
                .browsers_info(|app_id| Some(record(app_id, 2_000)))
                .expect("one browser")[0]
                .notification_app,
            Some(NotificationAppInfo {
                subscribed: false,
                enabled: true,
                last_seen_ns: 2_000,
            })
        );
        assert_eq!(
            anchor.browsers_info(|_| None).expect("one browser")[0].notification_app,
            None
        );
    }

    #[test]
    fn an_unknown_browser_holds_neither_an_install_nor_an_app() {
        let mut anchor = anchor();

        anchor.start_notification_app_link(42, link_principal(1), 5_000);
        anchor.point_at_notification_app(42, 7);

        assert_eq!(anchor.browser_awaiting_link(link_principal(1), 2_000), None);
        assert_eq!(anchor.notification_app(42), None);
    }

    #[test]
    fn a_key_a_browser_signs_with_is_recognised_in_either_slot() {
        let mut anchor = anchor();
        anchor
            .resolve_browser(
                browser_key(1),
                successor_key(1),
                description("Safari on iPhone"),
                1_000,
            )
            .unwrap();

        assert!(anchor.browser_signs_as(Principal::self_authenticating(browser_key(1))));
        assert!(anchor.browser_signs_as(Principal::self_authenticating(successor_key(1))));
        assert!(!anchor.browser_signs_as(Principal::self_authenticating(browser_key(2))));
    }

    #[test]
    fn an_unseen_key_registers_a_new_device() {
        let mut anchor = anchor();

        let (id, _) = anchor
            .resolve_browser(
                browser_key(1),
                successor_key(1),
                description("Chrome on MacBook"),
                1_000,
            )
            .unwrap();

        assert_eq!(id, 0);
        assert_eq!(anchor.browsers().len(), 1);
        assert_eq!(
            anchor.browsers()[0].description,
            description("Chrome on MacBook")
        );
        assert_eq!(anchor.browsers()[0].current_browser_key, browser_key(1));
        assert_eq!(anchor.browsers()[0].created_at, 1_000);
    }

    #[test]
    fn a_browser_that_rotates_reuses_its_entry_and_keeps_its_description() {
        let mut anchor = anchor();
        let (id, _) = anchor
            .resolve_browser(
                browser_key(1),
                successor_key(1),
                description("Chrome on MacBook"),
                1_000,
            )
            .unwrap();

        let (again, _) = anchor
            .resolve_browser(
                successor_key(1),
                browser_key(2),
                description("Something else"),
                2_000,
            )
            .unwrap();

        assert_eq!(again, id);
        assert_eq!(anchor.browsers().len(), 1);
        assert_eq!(
            anchor.browsers()[0].description,
            description("Chrome on MacBook")
        );
    }

    #[test]
    fn registration_stamps_both_timestamps() {
        let mut anchor = anchor();

        anchor
            .resolve_browser(
                browser_key(1),
                successor_key(1),
                description("Chrome"),
                1_000,
            )
            .unwrap();

        assert_eq!(anchor.browsers()[0].created_at, 1_000);
        assert_eq!(anchor.browsers()[0].last_used, 1_000);
    }

    #[test]
    fn reuse_advances_last_used_and_leaves_created_at_alone() {
        let mut anchor = anchor();
        anchor
            .resolve_browser(
                browser_key(1),
                successor_key(1),
                description("Chrome"),
                1_000,
            )
            .unwrap();

        anchor
            .resolve_browser(
                successor_key(1),
                browser_key(2),
                description("Chrome"),
                5_000,
            )
            .unwrap();

        assert_eq!(anchor.browsers()[0].created_at, 1_000);
        assert_eq!(anchor.browsers()[0].last_used, 5_000);
    }

    #[test]
    fn a_key_this_anchor_has_not_seen_registers_a_fresh_device() {
        let mut anchor = anchor();
        anchor
            .resolve_browser(
                browser_key(1),
                successor_key(1),
                description("Chrome"),
                1_000,
            )
            .unwrap();

        let (id, _) = anchor
            .resolve_browser(
                browser_key(2),
                successor_key(2),
                description("Firefox"),
                2_000,
            )
            .unwrap();

        assert_eq!(id, 1);
        assert_eq!(anchor.browsers().len(), 2);
    }

    #[test]
    fn ids_are_never_reused() {
        let mut anchor = anchor();
        let (first, _) = anchor
            .resolve_browser(
                browser_key(1),
                successor_key(1),
                description("Chrome"),
                1_000,
            )
            .unwrap();
        anchor.browsers.clear();

        let (second, _) = anchor
            .resolve_browser(
                browser_key(1),
                successor_key(1),
                description("Chrome"),
                2_000,
            )
            .unwrap();

        assert_ne!(second, first);
        assert_eq!(second, 1);
    }

    #[test]
    fn registering_past_the_cap_drops_the_least_recently_used_and_never_fails() {
        let mut anchor = anchor();
        for index in 0..MAX_BROWSERS {
            anchor
                .resolve_browser(
                    browser_key(index as u8),
                    successor_key(index as u8),
                    description(&format!("device-{index}")),
                    index as u64 + 1,
                )
                .unwrap();
        }

        let (newest, dropped) = anchor
            .resolve_browser(
                browser_key(200),
                successor_key(200),
                description("newest"),
                10_000,
            )
            .unwrap();

        assert_eq!(anchor.browsers().len(), MAX_BROWSERS);
        assert!(anchor.browsers().iter().any(|d| d.id == newest));
        assert!(!anchor
            .browsers()
            .iter()
            .any(|b| b.description == description("device-0")));
        assert!(anchor
            .browsers()
            .iter()
            .any(|b| b.description == description("device-1")));
        assert_eq!(dropped, vec![0]);
    }

    #[test]
    fn the_cap_evicts_on_use_rather_than_on_enrolment() {
        let mut anchor = anchor();
        let (first, _) = anchor
            .resolve_browser(browser_key(0), successor_key(0), description("oldest"), 1)
            .unwrap();
        for index in 1..MAX_BROWSERS {
            anchor
                .resolve_browser(
                    browser_key(index as u8),
                    successor_key(index as u8),
                    description(&format!("device-{index}")),
                    index as u64 + 1,
                )
                .unwrap();
        }
        anchor
            .resolve_browser(
                successor_key(0),
                rotating_key(0, 200),
                description("oldest"),
                9_000,
            )
            .unwrap();

        let (_, dropped) = anchor
            .resolve_browser(
                browser_key(200),
                successor_key(200),
                description("newest"),
                10_000,
            )
            .unwrap();

        assert_eq!(dropped, vec![1]);
        assert!(anchor.browsers().iter().any(|device| device.id == first));
    }

    #[test]
    fn a_browser_that_clears_storage_evicts_its_own_records_before_a_used_one() {
        let mut anchor = anchor();
        // The phone rotates on every sign-in, as a browser that kept its storage does.
        let (kept, _) = anchor
            .resolve_browser(browser_key(0), rotating_key(0, 1), description("phone"), 1)
            .unwrap();
        for wipe in 0..MAX_BROWSERS as u64 {
            anchor
                .resolve_browser(
                    rotating_key(0, wipe as u8 + 1),
                    rotating_key(0, wipe as u8 + 2),
                    description("phone"),
                    1_000 + wipe * 10,
                )
                .unwrap();
            // A wiped browser has no key to promote, so each pass is a browser this
            // anchor has never seen.
            anchor
                .resolve_browser(
                    browser_key(wipe as u8 + 1),
                    successor_key(wipe as u8 + 1),
                    description(&format!("wiped-{wipe}")),
                    1_001 + wipe * 10,
                )
                .unwrap();
        }

        assert!(anchor.browsers().iter().any(|device| device.id == kept));
    }

    #[test]
    fn a_wiped_browser_presenting_a_fresh_key_is_a_new_device() {
        let mut anchor = anchor();
        let (before, _) = anchor
            .resolve_browser(
                browser_key(1),
                successor_key(1),
                description("Chrome"),
                1_000,
            )
            .unwrap();

        let (after, _) = anchor
            .resolve_browser(
                browser_key(2),
                successor_key(2),
                description("Chrome"),
                2_000,
            )
            .unwrap();

        assert_ne!(after, before);
        assert_eq!(anchor.browsers().len(), 2);
    }

    #[test]
    fn a_successor_is_accepted_and_takes_over_from_the_key_it_replaces() {
        let mut anchor = anchor();
        let (id, _) = anchor
            .resolve_browser(
                browser_key(1),
                successor_key(1),
                description("Chrome"),
                1_000,
            )
            .unwrap();

        let (again, _) = anchor
            .resolve_browser(
                successor_key(1),
                browser_key(2),
                description("Chrome"),
                2_000,
            )
            .unwrap();

        assert_eq!(again, id);
        assert_eq!(anchor.browsers().len(), 1);
        assert_eq!(anchor.browsers()[0].current_browser_key, successor_key(1));
        assert_eq!(anchor.browsers()[0].next_browser_key, browser_key(2));
    }

    #[test]
    fn the_key_a_successor_replaced_is_retired() {
        let mut anchor = anchor();
        let (id, _) = anchor
            .resolve_browser(
                browser_key(1),
                successor_key(1),
                description("Chrome"),
                1_000,
            )
            .unwrap();
        anchor
            .resolve_browser(
                successor_key(1),
                browser_key(2),
                description("Chrome"),
                2_000,
            )
            .unwrap();

        let (after, _) = anchor
            .resolve_browser(
                browser_key(1),
                successor_key(3),
                description("Chrome"),
                3_000,
            )
            .unwrap();

        assert_ne!(after, id);
        assert_eq!(anchor.browsers().len(), 2);
    }

    /// A response that never reached the browser leaves it proving with the key the entry
    /// has already retired. That is refused rather than registered: a second list for one
    /// browser is exactly what a dropped response must not cost, and the browser holds the
    /// successor that does resolve.
    #[test]
    fn a_retired_key_is_refused_rather_than_registered() {
        let mut anchor = anchor();
        anchor
            .resolve_browser(
                browser_key(1),
                successor_key(1),
                description("Chrome"),
                1_000,
            )
            .unwrap();

        // The successor it re-announces is the one this entry is already waiting for, which
        // is the shape a retry actually takes: the browser has not moved on either.
        let retried = anchor.resolve_browser(
            browser_key(1),
            successor_key(1),
            description("Chrome"),
            2_000,
        );

        assert_eq!(retried, Err(BrowserError::StaleBrowserKey));
        assert_eq!(anchor.browsers().len(), 1);
        assert_eq!(anchor.browsers()[0].next_browser_key, successor_key(1));
    }

    /// The other half of the same rule, from the browser's side: promoting the successor
    /// it announced is what gets it back to its own entry.
    #[test]
    fn promoting_the_announced_successor_resolves_the_same_browser() {
        let mut anchor = anchor();
        let (id, _) = anchor
            .resolve_browser(
                browser_key(1),
                successor_key(1),
                description("Chrome"),
                1_000,
            )
            .unwrap();

        let (again, _) = anchor
            .resolve_browser(
                successor_key(1),
                successor_key(2),
                description("Chrome"),
                2_000,
            )
            .unwrap();

        assert_eq!(again, id);
        assert_eq!(anchor.browsers().len(), 1);
        assert_eq!(anchor.browsers()[0].current_browser_key, successor_key(1));
        assert_eq!(anchor.browsers()[0].next_browser_key, successor_key(2));
    }

    /// A browser signing a call for itself is recognised by the key it still holds,
    /// which is the successor it announced, never the one the sign-in retired.
    #[test]
    fn a_browser_is_recognised_by_the_key_it_still_holds() {
        let mut anchor = anchor();
        let (id, _) = anchor
            .resolve_browser(
                browser_key(1),
                successor_key(1),
                description("Chrome"),
                1_000,
            )
            .unwrap();

        assert_eq!(
            anchor.browser_by_principal(Principal::self_authenticating(successor_key(1))),
            Some(id)
        );
        assert_eq!(
            anchor.browser_by_principal(Principal::self_authenticating(browser_key(1))),
            None,
            "the key the sign-in retired must not name a browser"
        );
        assert_eq!(
            anchor.browser_by_principal(Principal::self_authenticating(browser_key(9))),
            None
        );
    }

    #[test]
    fn a_claim_token_is_signed_by_the_key_the_browser_still_holds() {
        let retired = signing_key(1);
        let held = signing_key(2);
        let mut anchor = anchor();
        let (id, _) = anchor
            .resolve_browser(
                public_key(&retired),
                public_key(&held),
                description("Safari on iPhone"),
                1_000,
            )
            .unwrap();

        assert_eq!(
            anchor.browser_that_signed_claim(
                &claim_token(&held, 10_000, 10_001, 5_000),
                10_001,
                5_000
            ),
            Some(id)
        );
        assert_eq!(
            anchor.browser_that_signed_claim(
                &claim_token(&retired, 10_000, 10_001, 5_000),
                10_001,
                5_000
            ),
            None,
            "the key the sign-in retired must not sign a claim token"
        );
    }

    #[test]
    fn a_claim_token_signed_for_another_offering_anchor_names_no_browser() {
        let held = signing_key(2);
        let mut anchor = anchor();
        anchor
            .resolve_browser(
                public_key(&signing_key(1)),
                public_key(&held),
                description("Safari on iPhone"),
                1_000,
            )
            .unwrap();

        assert_eq!(
            anchor.browser_that_signed_claim(
                &claim_token(&held, 10_002, 10_001, 5_000),
                10_001,
                5_000
            ),
            None
        );
    }

    #[test]
    fn rotating_repeatedly_keeps_the_same_browser() {
        let mut anchor = anchor();
        let (id, _) = anchor
            .resolve_browser(browser_key(0), browser_key(1), description("Chrome"), 1)
            .unwrap();

        for step in 1..10u8 {
            let (again, _) = anchor
                .resolve_browser(
                    browser_key(step),
                    browser_key(step + 1),
                    description("Chrome"),
                    step as u64 * 100,
                )
                .unwrap();
            assert_eq!(again, id);
        }

        assert_eq!(anchor.browsers().len(), 1);
    }

    /// Presented keys are visible on the wire, so announcing one another browser is about to
    /// present would otherwise take over its entry when it does.
    #[test]
    fn a_successor_another_browser_holds_is_refused() {
        let mut anchor = anchor();
        anchor
            .resolve_browser(
                browser_key(1),
                successor_key(1),
                description("Chrome"),
                1_000,
            )
            .unwrap();

        let stealing_the_key = anchor.resolve_browser(
            browser_key(2),
            browser_key(1),
            description("Firefox"),
            2_000,
        );
        let stealing_the_successor = anchor.resolve_browser(
            browser_key(2),
            successor_key(1),
            description("Firefox"),
            2_000,
        );

        assert_eq!(stealing_the_key, Err(BrowserError::SuccessorAlreadyInUse));
        assert_eq!(
            stealing_the_successor,
            Err(BrowserError::SuccessorAlreadyInUse)
        );
        assert_eq!(anchor.browsers().len(), 1);
    }

    /// The browser that already holds it is re-announcing, which a retry does.
    #[test]
    fn a_second_sign_in_from_a_key_a_browser_never_announced_is_a_new_browser() {
        let mut anchor = anchor();
        let (id, _) = anchor
            .resolve_browser(
                browser_key(1),
                successor_key(1),
                description("Chrome"),
                1_000,
            )
            .unwrap();

        // Neither slot holds it, so there is nothing to say this is the same browser.
        let (other, _) = anchor
            .resolve_browser(
                browser_key(7),
                successor_key(7),
                description("Chrome"),
                2_000,
            )
            .unwrap();

        assert_ne!(other, id);
        assert_eq!(anchor.browsers().len(), 2);
    }

    #[test]
    fn a_browser_cannot_name_itself_its_own_successor() {
        let mut anchor = anchor();

        // Rotation is what stops a leaked key from outliving one sign-in. A browser that
        // announced the key it is presenting would keep it alive for as long as it kept
        // asking, and so would whoever leaked it.
        assert_eq!(
            anchor.resolve_browser(browser_key(1), browser_key(1), description("Chrome"), 1_000),
            Err(BrowserError::SuccessorMatchesCurrent)
        );
        assert!(anchor.browsers().is_empty());
    }

    #[test]
    fn a_registered_browser_cannot_stop_rotating_either() {
        let mut anchor = anchor();
        anchor
            .resolve_browser(
                browser_key(1),
                successor_key(1),
                description("Chrome"),
                1_000,
            )
            .unwrap();

        assert_eq!(
            anchor.resolve_browser(
                successor_key(1),
                successor_key(1),
                description("Chrome"),
                2_000
            ),
            Err(BrowserError::SuccessorMatchesCurrent)
        );
        // The entry is left as it was, still awaiting a successor it has not seen.
        assert_eq!(anchor.browsers()[0].current_browser_key, browser_key(1));
        assert_eq!(anchor.browsers()[0].next_browser_key, successor_key(1));
    }

    /// A browser has one route: pointing at a record takes the address it registered for
    /// itself, and what that address was sent goes with it.
    #[test]
    fn pointing_at_an_app_takes_the_browsers_own_address() {
        let (mut anchor, id) = anchor_with_browser();
        anchor
            .set_webpush_subscription(id, Some(subscription_at("https://push.example/one", 1_000)));
        anchor
            .notifications_for_browser_mut(id)
            .expect("a listed browser")
            .push(InboxNotification {
                inbox_notification_id: 0,
                kind: InboxNotificationKind::App {
                    account_principal: Principal::from_slice(&[9; 10]),
                },
                sender: Principal::from_slice(&[7; 10]),
                notification_id: 1,
                expires_at_ns: u64::MAX,
            });

        anchor.point_at_notification_app(id, 7);

        assert!(anchor.webpush_subscription(id).is_none());
        assert_eq!(anchor.notifications_for_browser(id).len(), 1);
    }

    /// The other half of one route per browser: registering an address of its own is how
    /// a browser leaves the record it points at. An install still running is not a route,
    /// so it is left where it is.
    #[test]
    fn registering_an_address_of_its_own_leaves_the_record_it_points_at() {
        let (mut anchor, id) = anchor_with_browser();
        anchor.point_at_notification_app(id, 7);

        assert_eq!(anchor.leave_notification_app(id), Some(7));
        assert!(anchor.notification_app(id).is_none());

        anchor.start_notification_app_link(id, link_principal(1), u64::MAX);

        assert_eq!(anchor.leave_notification_app(id), None);
        assert!(anchor.notification_app(id).is_some());
    }

    /// A worker reads only the entry its push named, so an entry waiting when delivery is
    /// switched off is never shown in place of another, and the inbox is shared with the
    /// entry's installed web apps.
    #[test]
    fn switching_delivery_off_keeps_what_was_queued() {
        let (mut anchor, id) = anchor_with_browser();
        anchor.point_at_notification_app(id, 7);
        anchor
            .notifications_for_browser_mut(id)
            .expect("a listed browser")
            .push(InboxNotification {
                inbox_notification_id: 0,
                kind: InboxNotificationKind::App {
                    account_principal: Principal::from_slice(&[9; 10]),
                },
                sender: Principal::from_slice(&[7; 10]),
                notification_id: 1,
                expires_at_ns: u64::MAX,
            });

        anchor.disable_notification_app(id);

        assert_eq!(anchor.notifications_for_browser(id).len(), 1);
    }

    /// An install that has not completed is a route of its own: what was posted while
    /// the entry pointed at the app before it is unreadable by the app that finishes.
    #[test]
    fn finishing_an_install_over_an_old_app_keeps_what_is_waiting() {
        let (mut anchor, id) = anchor_with_browser();
        anchor.point_at_notification_app(id, 7);
        anchor
            .notifications_for_browser_mut(id)
            .expect("a listed browser")
            .push(InboxNotification {
                inbox_notification_id: 0,
                kind: InboxNotificationKind::App {
                    account_principal: Principal::from_slice(&[9; 10]),
                },
                sender: Principal::from_slice(&[7; 10]),
                notification_id: 1,
                expires_at_ns: u64::MAX,
            });
        anchor.start_notification_app_link(id, link_principal(1), u64::MAX);

        anchor.point_at_notification_app(id, 8);

        assert_eq!(anchor.notifications_for_browser(id).len(), 1);
    }

    #[test]
    fn taking_over_an_app_this_identity_already_switched_on_keeps_it_on() {
        let (mut anchor, id) = anchor_with_browser();
        anchor.point_at_notification_app(id, 7);
        let (second, _) = anchor
            .resolve_browser(
                browser_key(2),
                successor_key(2),
                description("Safari on iPhone"),
                1_000,
            )
            .unwrap();

        anchor.point_at_notification_app(second, 7);

        assert_eq!(
            anchor.notification_app(second),
            Some(&NotificationAppRef::Linked {
                app_id: 7,
                enabled: true,
                muted_applications: BTreeSet::new(),
            })
        );
    }

    /// Two entries of one identity, the second linked to the first as sharing its device.
    fn linked_pair() -> (Anchor, BrowserId, BrowserId) {
        let (mut anchor, safari) = anchor_with_browser();
        let (installed_app, _) = anchor
            .resolve_browser(
                browser_key(2),
                successor_key(2),
                description("Installed app on iPhone"),
                2_000,
            )
            .unwrap();
        anchor.link_same_device(installed_app, safari, &BTreeSet::new());
        (anchor, safari, installed_app)
    }

    /// Signs in from enough new browsers, each used later than the last, to evict the
    /// least recently used entry.
    fn evict_the_oldest(anchor: &mut Anchor) -> Vec<BrowserId> {
        let mut evicted_browser_ids = Vec::new();
        for seed in 10..=40u8 {
            let (_, dropped) = anchor
                .resolve_browser(
                    browser_key(seed),
                    successor_key(seed),
                    description("Chrome on a Mac"),
                    10_000 + u64::from(seed),
                )
                .unwrap();
            evicted_browser_ids.extend(dropped);
            if !evicted_browser_ids.is_empty() {
                break;
            }
        }
        evicted_browser_ids
    }

    #[test]
    fn a_link_names_its_entry_while_the_identity_has_it() {
        let (anchor, safari, installed_app) = linked_pair();

        assert_eq!(anchor.same_device_browser_of(installed_app), Some(safari));
    }

    #[test]
    fn evicting_an_entry_clears_every_link_to_it() {
        let (mut anchor, safari, installed_app) = linked_pair();
        // The installed app is used again, so Safari's is the entry to go.
        anchor.stamp_browser_use(installed_app, 5_000);

        assert_eq!(evict_the_oldest(&mut anchor), vec![safari]);

        assert_eq!(anchor.same_device_browser_of(installed_app), None);
        assert_eq!(
            anchor
                .browser(installed_app)
                .and_then(|browser| browser.same_device_browser_id),
            None
        );
    }

    #[test]
    fn a_link_to_an_entry_the_identity_no_longer_has_names_nothing() {
        let (mut anchor, safari, installed_app) = linked_pair();
        anchor.stamp_browser_use(installed_app, 5_000);
        evict_the_oldest(&mut anchor);
        // Put the stale pointer back, as a rollback could leave it.
        anchor.link_same_device(installed_app, safari, &BTreeSet::new());

        assert_eq!(anchor.same_device_browser_of(installed_app), None);
    }
}
