//! PPU (Precompiled Pascal Unit) file format support
//!
//! Serialization: postcard (serde-based, varint-compact, actively maintained).
//! Format version 2 — bincode 1's legacy format is not readable by this
//! version; old `.ppu` files fail deserialization and must be recompiled
//! (`.ppu` is a SHA-256-keyed cache, so invalidation is the intended behavior,
//! not a compatibility burden).

use crate::ast::{Module, ModuleError, ModuleResult};
use serde::{Deserialize, Serialize};
use std::fs;
use std::path::Path;

/// PPU file format for precompiled units
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct PpuFile {
    pub version: u32,
    pub module: Module,
    pub checksum: u64,
}

impl PpuFile {
    /// Create a new PPU file
    pub fn new(module: Module) -> Self {
        let checksum = Self::calculate_checksum(&module);
        Self {
            version: 2,
            module,
            checksum,
        }
    }

    /// Load a PPU file from disk
    pub fn load<P: AsRef<Path>>(path: P) -> ModuleResult<Self> {
        let data = fs::read(path.as_ref()).map_err(|e| {
            ModuleError::LoadError(path.as_ref().display().to_string(), e.to_string())
        })?;

        let ppu: PpuFile = postcard::from_bytes(&data).map_err(|e| {
            ModuleError::LoadError(path.as_ref().display().to_string(), e.to_string())
        })?;
        Ok(ppu)
    }

    /// Save a PPU file to disk
    pub fn save<P: AsRef<Path>>(&self, path: P) -> ModuleResult<()> {
        let data = postcard::to_allocvec(self).map_err(|e| {
            ModuleError::LoadError(path.as_ref().display().to_string(), e.to_string())
        })?;

        fs::write(path.as_ref(), data)
            .map_err(|e| ModuleError::LoadError(path.as_ref().display().to_string(), e.to_string()))
    }

    /// Calculate checksum for a module
    fn calculate_checksum(module: &Module) -> u64 {
        use std::collections::hash_map::DefaultHasher;
        use std::hash::{Hash, Hasher};

        let mut hasher = DefaultHasher::new();
        module.name.hash(&mut hasher);
        hasher.finish()
    }

    /// Verify checksum
    pub fn verify_checksum(&self) -> bool {
        self.checksum == Self::calculate_checksum(&self.module)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn fixture_module() -> Module {
        Module {
            name: "SysUtils".to_string(),
            unit: crate::ast::Unit {
                name: "SysUtils".to_string(),
                uses: vec![],
                interface: crate::ast::UnitInterface {
                    uses: vec![],
                    types: vec![],
                    constants: vec![],
                    variables: vec![],
                    procedures: vec![],
                    functions: vec![],
                    classes: vec![],
                    interfaces: vec![],
                },
                implementation: crate::ast::UnitImplementation {
                    uses: vec![],
                    types: vec![],
                    constants: vec![],
                    variables: vec![],
                    procedures: vec![],
                    functions: vec![],
                    classes: vec![],
                    interfaces: vec![],
                    initialization: None,
                    finalization: None,
                },
            },
            dependencies: vec!["System".to_string()],
        }
    }

    #[test]
    fn test_ppu_save_load_round_trip() {
        let dir = std::env::temp_dir().join("pascal_ppu_roundtrip_test");
        fs::create_dir_all(&dir).expect("temp dir");
        let path = dir.join("test_unit_v2.ppu");

        let ppu = PpuFile::new(fixture_module());
        ppu.save(&path).expect("save should succeed");

        let loaded = PpuFile::load(&path).expect("load should succeed");
        assert_eq!(loaded.version, 2);
        assert_eq!(loaded.module.name, "SysUtils");
        assert_eq!(loaded.module.dependencies, vec!["System".to_string()]);
        assert_eq!(
            loaded.checksum, ppu.checksum,
            "round trip must preserve the checksum"
        );
        assert!(loaded.verify_checksum());
        assert_eq!(
            loaded.module.unit.name, ppu.module.unit.name,
            "round trip must preserve the unit"
        );

        let _ = fs::remove_file(&path);
    }

    #[test]
    fn test_ppu_load_rejects_unparseable_data() {
        let dir = std::env::temp_dir().join("pascal_ppu_roundtrip_test");
        fs::create_dir_all(&dir).expect("temp dir");
        let path = dir.join("garbage.ppu");
        // Not a postcard payload — must surface as LoadError (so callers can
        // recompile), never panic.
        fs::write(&path, b"not a ppu file").expect("write fixture");

        assert!(PpuFile::load(&path).is_err(), "garbage must fail to load");
        let _ = fs::remove_file(&path);
    }

    #[test]
    fn test_ppu_checksum_distinguishes_modules() {
        // Kills constant-checksum mutants (`calculate_checksum -> 0/1`): the
        // round-trip test compares loaded vs saved checksums — both computed
        // by the same (possibly mutated) function, so constants survive it.
        // Distinct modules must hash differently.
        let mut other = fixture_module();
        other.name = "OtherUnit".to_string();
        other.unit.name = "OtherUnit".to_string();

        let ppu_a = PpuFile::new(fixture_module());
        let ppu_b = PpuFile::new(other);
        assert_ne!(
            ppu_a.checksum, ppu_b.checksum,
            "distinct modules must produce distinct checksums"
        );
    }

    #[test]
    fn test_ppu_verify_checksum_rejects_tampered() {
        // Kills `verify_checksum -> true`: the only existing assertion is the
        // positive path (valid checksum passes); a tampered checksum must fail.
        let mut tampered = PpuFile::new(fixture_module());
        tampered.checksum = tampered.checksum.wrapping_add(1);
        assert!(
            !tampered.verify_checksum(),
            "tampered checksum must fail verification"
        );
    }

    #[test]
    fn test_ppu_load_rejects_truncated_data() {
        let dir = std::env::temp_dir().join("pascal_ppu_roundtrip_test");
        fs::create_dir_all(&dir).expect("temp dir");
        let path = dir.join("truncated.ppu");

        let ppu = PpuFile::new(fixture_module());
        let data = postcard::to_allocvec(&ppu).expect("encode");
        fs::write(&path, &data[..data.len() / 2]).expect("write fixture");

        assert!(
            PpuFile::load(&path).is_err(),
            "truncated payloads must fail to load"
        );
        let _ = fs::remove_file(&path);
    }
}
