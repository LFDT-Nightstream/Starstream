use super::*;
use pgl_wasm::nebula::WasmLimits;
use std::num::NonZeroUsize;

#[derive(Clone, Copy, Debug, Default)]
pub(super) struct Widths([u8; 11]);

impl Widths {
    fn from_limits(limits: WasmLimits) -> Self {
        let WasmLimits {
            pc,
            function,
            event,
            slot,
            stack,
            linear_memory,
            global,
            call_depth,
            host_depth,
            table,
            table_index,
        } = limits;
        Self(
            [
                pc,
                function,
                event,
                slot,
                stack,
                linear_memory,
                global,
                call_depth,
                host_depth,
                table,
                table_index,
            ]
            .map(|v| v as u8),
        )
    }

    fn limits(self) -> WasmLimits {
        let [
            pc,
            function,
            event,
            slot,
            stack,
            linear_memory,
            global,
            call_depth,
            host_depth,
            table,
            table_index,
        ] = self.0.map(usize::from);
        WasmLimits {
            pc,
            function,
            event,
            slot,
            stack,
            linear_memory,
            global,
            call_depth,
            host_depth,
            table,
            table_index,
        }
    }

    pub fn include(&mut self, other: Self) {
        for (a, b) in self.0.iter_mut().zip(other.0) {
            *a = (*a).max(b);
        }
    }

    fn measure(
        preload: &pgl_wasm::WasmMemoryPreload,
        trace: &[WasmVmStep],
    ) -> wasmtime::Result<Self> {
        let mut widths = Self::from_limits(WasmLimits::of(&[preload], &[])?);
        for row in trace {
            let witness = pgl_wasm::batch::build_batched_witness(std::slice::from_ref(row), 1, 0)?;
            widths.include(Self::from_limits(WasmLimits::of(&[], &[witness])?));
        }
        Ok(widths)
    }

    pub fn require_fit(
        size: WasmSize,
        preload: &pgl_wasm::WasmMemoryPreload,
        trace: &[WasmVmStep],
    ) -> wasmtime::Result<WasmSize> {
        ensure!(
            trace.len() <= size.max_rows()
                && size
                    .limits()
                    .holds(&Self::measure(preload, trace)?.limits()),
            "captured WASM run exceeds the requested {size:?} profile"
        );
        Ok(size)
    }

    pub fn for_run(
        preload: &pgl_wasm::WasmMemoryPreload,
        trace: &[WasmVmStep],
    ) -> wasmtime::Result<(WasmSize, Self)> {
        let widths = Self::measure(preload, trace)?;
        let size = WasmSize::smallest(&widths.limits(), trace.len())
            .context("no fixed WASM envelope holds the captured program and run")?;
        Ok((size, widths))
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Encode, Decode)]
pub(super) struct Shape {
    #[n(0)]
    widths: [u8; 11],
    #[n(1)]
    rows: u16,
    #[n(2)]
    segments: u8,
}

impl Shape {
    pub fn select(widths: Widths, max_trace: usize) -> Option<Self> {
        let rows = NonZeroUsize::new(max_trace.min(WasmSize::Small.rows().get()))?.get();
        let segments = max_trace.div_ceil(rows);
        let shape = Self {
            widths: widths.0,
            rows: rows.try_into().ok()?,
            segments: segments.try_into().ok()?,
        };
        shape.geometry().ok()?;
        Some(shape)
    }

    pub fn rows(self) -> NonZeroUsize {
        NonZeroUsize::new(self.rows.into()).expect("validated automatic row count")
    }

    pub fn geometry(self) -> wasmtime::Result<nebula::Geometry> {
        let limits = Widths(self.widths).limits();
        ensure!(
            WasmSize::Large.limits().holds(&limits),
            "automatic widths exceed largest supported WASM envelope"
        );
        let rows = usize::from(self.rows);
        let segments = usize::from(self.segments);
        static CAP: std::sync::OnceLock<nebula::Geometry> = std::sync::OnceLock::new();
        let cap = CAP.get_or_init(|| WasmSize::Small.geometry());
        ensure!(
            (1..=WasmSize::Small.rows().get()).contains(&rows) && (1..=64).contains(&segments),
            "automatic trace dimensions exceed the supported range"
        );
        let (_, used) = limits.regions()?;
        let [r, mu] = used.map(|cells| cells.next_power_of_two().ilog2() as usize);
        ensure!(
            r <= cap.r && mu <= cap.mu,
            "automatic memory exceeds the supported single-step package envelope"
        );
        let g = nebula::Geometry::new(
            r,
            mu,
            rows * (cap.b_ops / WasmSize::Small.rows().get()),
            1,
            segments,
        )
        .context("invalid automatic Nebula geometry")?;
        // ProtogaLattice.Protocols.Memory.Geometry.FitsWord
        ensure!(
            (g.cells() as u128) << (32 + g.w_ts) <= u128::from(Fq::ORDER_U64),
            "automatic memory tuples exceed the field"
        );
        Ok(g)
    }

    pub fn source_profile(
        self,
        preload: &pgl_wasm::WasmMemoryPreload,
    ) -> wasmtime::Result<WasmSize> {
        let needed = WasmLimits::of(&[preload], &[])?;
        ensure!(
            Widths(self.widths).limits().holds(&needed),
            "automatic widths do not hold the authenticated program"
        );
        WasmSize::smallest(&needed, 1)
            .context("no fixed WASM profile holds the authenticated program")
    }

    pub fn application(self, geometry: &nebula::Geometry) -> wasmtime::Result<WasmApplication> {
        Ok(WasmApplication::new(
            geometry,
            Widths(self.widths).limits().regions()?.0,
            self.rows(),
        )?)
    }
}

pub(super) struct Packages {
    pub cache: PathBuf,
    pub emitter: PathBuf,
    pub installed_only: bool,
    pub fixed: BTreeMap<WasmSize, PackageDirectory>,
}

pub(super) enum PackageDirectory {
    Installed(PathBuf),
    Temporary {
        staging: tempfile::TempDir,
        destination: PathBuf,
    },
}

impl PackageDirectory {
    pub fn path(&self) -> &std::path::Path {
        match self {
            Self::Installed(p) => p.as_path(),
            Self::Temporary { staging, .. } => staging.path(),
        }
    }
    pub fn publish(&mut self) -> wasmtime::Result<()> {
        let Self::Temporary {
            staging,
            destination,
        } = self
        else {
            return Ok(());
        };
        let parent = destination
            .parent()
            .context("package cache has no parent")?;
        std::fs::create_dir_all(parent)?;
        match std::fs::rename(staging.path(), &*destination) {
            Ok(()) => (),
            Err(_) if destination.is_dir() => (),
            Err(error) if error.kind() == std::io::ErrorKind::CrossesDevices => {
                let local = tempfile::tempdir_in(parent)?;
                for entry in std::fs::read_dir(staging.path())? {
                    let entry = entry?;
                    std::fs::copy(entry.path(), local.path().join(entry.file_name()))?;
                }
                if let Err(error) = std::fs::rename(local.path(), &*destination)
                    && !destination.is_dir()
                {
                    return Err(error.into());
                }
            }
            Err(error) => return Err(error.into()),
        }
        *self = Self::Installed(destination.clone());
        Ok(())
    }
}

impl Packages {
    pub fn directory(
        &self,
        shape: Shape,
        g: &nebula::Geometry,
        width: usize,
        generate: bool,
    ) -> wasmtime::Result<PackageDirectory> {
        self.emit(
            &format!(
                "v1-w{width}-r{}-m{}-rows{}-s{}",
                g.r, g.mu, shape.rows, g.s_max
            ),
            "automatic",
            width,
            &[g.r, g.mu, usize::from(shape.rows), g.n, g.s_max],
            generate,
        )
    }

    pub fn emit(
        &self,
        key: &str,
        profile: &str,
        width: usize,
        parameters: &[usize],
        persist: bool,
    ) -> wasmtime::Result<PackageDirectory> {
        let dir = self.cache.join(key);
        if dir.is_dir() {
            return Ok(PackageDirectory::Installed(dir));
        }
        ensure!(
            persist || !self.installed_only,
            "missing installed automatic memory package at {}",
            dir.display()
        );
        let staging = if persist {
            std::fs::create_dir_all(&self.cache)?;
            tempfile::tempdir_in(&self.cache)?
        } else {
            tempfile::tempdir()?
        };
        let status = std::process::Command::new(&self.emitter)
            .arg(profile)
            .arg(width.to_string())
            .arg(staging.path())
            .args(parameters.iter().map(usize::to_string))
            .status()
            .with_context(|| {
                format!(
                    "running trusted memory package emitter {}",
                    self.emitter.display()
                )
            })?;
        ensure!(
            status.success(),
            "automatic memory package emitter failed: {status}"
        );
        let mut package = PackageDirectory::Temporary {
            staging,
            destination: dir,
        };
        if persist {
            package.publish()?;
        }
        Ok(package)
    }
}

pub(super) struct Application {
    pub shape: Shape,
    pub app: WasmApplication,
    pub package: Option<PackageDirectory>,
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn merged_widths_cover_each_program_and_only_the_longest_trace_sets_rows() {
        let mut widths = Widths::from_limits(WasmLimits {
            event: 6,
            ..WasmLimits::default()
        });
        widths.include(Widths::from_limits(WasmLimits {
            stack: 4,
            ..WasmLimits::default()
        }));
        let shape = Shape::select(widths, 19).unwrap();
        assert_eq!(shape.rows().get(), 19);
        let g = shape.geometry().unwrap();
        assert_eq!(g.b_ops, 19 * 8);
        assert!(g.rom_size() < WasmSize::Small.geometry().rom_size());
        assert!(g.ram_size() < WasmSize::Small.geometry().ram_size());
        assert_eq!(Shape::select(widths, 513).unwrap().segments, 2);
    }

    #[test]
    fn rejects_unbounded_dimensions_before_emission() {
        let shape = Shape {
            widths: [255; 11],
            rows: 1,
            segments: 1,
        };
        assert!(shape.geometry().is_err());
        let shape = Shape {
            widths: [0; 11],
            rows: u16::MAX,
            segments: 1,
        };
        assert!(shape.geometry().is_err());
        let shape = Shape {
            rows: 1,
            segments: 65,
            ..shape
        };
        assert!(shape.geometry().is_err());
        assert!(Shape::select(Widths::default(), 0).is_none());
        assert!(Shape::select(Widths::from_limits(WasmSize::Large.limits()), 1).is_none());
    }
    #[test]
    fn verifier_reuses_installed_geometry_and_rejects_a_different_shape_on_miss() {
        let root = tempfile::tempdir().unwrap();
        let config = Packages {
            cache: root.path().to_owned(),
            emitter: root.path().join("absent"),
            installed_only: true,
            fixed: BTreeMap::new(),
        };
        let one = Shape::select(Widths::default(), 1).unwrap();
        let two = Shape::select(Widths::default(), 2).unwrap();
        let g = one.geometry().unwrap();
        let directory = root
            .path()
            .join(format!("v1-w47-r{}-m{}-rows1-s1", g.r, g.mu));
        std::fs::create_dir(&directory).unwrap();
        assert_eq!(
            config.directory(one, &g, 47, false).unwrap().path(),
            directory
        );
        let error = config
            .directory(two, &two.geometry().unwrap(), 47, false)
            .err()
            .unwrap();
        assert!(
            error
                .to_string()
                .contains("missing installed automatic memory package")
        );
        assert_eq!(std::fs::read_dir(root.path()).unwrap().count(), 1);
    }
    #[test]
    fn prover_installs_a_verifier_package_without_rerunning_the_emitter() {
        let cache = tempfile::tempdir().unwrap();
        let staging = tempfile::tempdir().unwrap();
        std::fs::write(staging.path().join("ccs.bin"), b"verified package").unwrap();
        let destination = cache.path().join("packages").join("v1-small-w47");
        let mut package = PackageDirectory::Temporary {
            staging,
            destination: destination.clone(),
        };
        assert!(!destination.exists());
        package.publish().unwrap();
        package.publish().unwrap();
        assert_eq!(package.path(), destination);
        drop(package);
        assert_eq!(
            std::fs::read(destination.join("ccs.bin")).unwrap(),
            b"verified package"
        );
    }
    #[test]
    fn changing_cache_drops_generated_fallbacks_and_retains_operator_packages() {
        let root = tempfile::tempdir().unwrap();
        let pinned = root.path().join("pinned");
        let mut runtime = PglTransactionProver::new(PglPackages {
            fprime: root.path().join("lane"),
            wasm: BTreeMap::from([(WasmSize::Micro, pinned.clone())]),
            interleaving: root.path().join("interleaving"),
        })
        .unwrap();
        let emitter = root.path().join("absent");
        assert_eq!(runtime.wasm_profile, WasmProfile::Automatic);
        assert_eq!(runtime.automatic.cache, root.path().join("automatic"));
        assert!(runtime.automatic.installed_only);
        runtime.set_wasm_profile(WasmProfile::Small).unwrap();
        assert_eq!(runtime.wasm_profile, WasmProfile::Small);
        runtime.configure_wasm_packages(root.path().join("first"), emitter.clone());
        assert_eq!(runtime.wasm_profile, WasmProfile::Small);
        runtime.set_wasm_profile(WasmProfile::Automatic).unwrap();
        let temporary = tempfile::tempdir().unwrap();
        let scratch = temporary.path().to_owned();
        runtime.automatic.fixed.insert(
            WasmSize::Small,
            PackageDirectory::Temporary {
                staging: temporary,
                destination: root.path().join("first").join("v1-small-w47"),
            },
        );
        runtime
            .ensure_fixed_package(WasmSize::Small, false)
            .unwrap();
        assert!(!root.path().join("first").exists());
        runtime.enable_automatic(root.path().join("second"), emitter);
        assert!(!scratch.exists());
        runtime.require_installed_verifier_packages().unwrap();
        assert!(
            runtime
                .ensure_fixed_package(WasmSize::Small, false)
                .is_err()
        );
        runtime
            .ensure_fixed_package(WasmSize::Micro, false)
            .unwrap();
        assert_eq!(runtime.packages.wasm[&WasmSize::Micro], pinned);
    }
}
