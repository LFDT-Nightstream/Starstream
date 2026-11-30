use std::rc::Rc;

use miette::miette;
use starstream_compiler::WasmLinkage;
use wac_graph::{CompositionGraph, EncodeOptions, types::Package};
use wit_component::{
    ComponentEncoder, LibraryInfo, StringEncoding, embed_component_metadata, metadata,
};

use crate::CompileResult;

impl CompileResult {
    pub fn to_component(&self) -> miette::Result<Rc<[u8]>> {
        let mut cached = self.component.borrow_mut();
        if let Some(cached) = &*cached {
            return Ok(cached.clone());
        }

        let comp: Rc<[u8]> = self.to_component_inner()?.into();
        *cached = Some(comp.clone());
        Ok(comp)
    }

    fn to_component_inner(&self) -> miette::Result<Vec<u8>> {
        let Some(wasm) = &self.wasm else {
            return Err(miette!("CompileResult::to_component has no wasm"));
        };
        let mut encoder = ComponentEncoder::default();
        encoder.validate(true);
        encoder
            .module(wasm)
            .map_err(|e| miette!("ComponentEncoder::module failed: {e:?}"))?;

        // Imported core modules are combined into the main component using `ComponentEncoder`.
        for (name, bytes, linkage) in &self.libraries {
            if matches!(linkage, WasmLinkage::Core) {
                let (module, mut bindgen) = metadata::decode(bytes)
                    .map_err(|e| miette!("failed to decode library metadata: {e:?}"))?;
                let mut module = module.unwrap_or_else(|| bytes.to_vec());
                bindgen.resolve.worlds[bindgen.world].exports.clear();
                embed_component_metadata(
                    &mut module,
                    &bindgen.resolve,
                    bindgen.world,
                    StringEncoding::UTF8,
                    false,
                )
                .map_err(|e| miette!("failed to embed library metadata: {e:?}"))?;
                encoder
                    .library(
                        name,
                        &module,
                        LibraryInfo {
                            arguments: Default::default(),
                        },
                    )
                    .map_err(|e| miette!("ComponentEncoder::library failed: {e:?}"))?;
            }
        }

        let mut component = encoder
            .encode()
            .map_err(|e| miette!("ComponentEncoder::encode failed: {e:?}"))?;

        // Imported components are composed together using `wac_graph`.
        if self
            .libraries
            .iter()
            .any(|(_, _, linkage)| matches!(linkage, WasmLinkage::Component))
        {
            let mut graph = CompositionGraph::new();

            let root = Package::from_bytes("root", None, component, graph.types_mut()).unwrap();
            let root = graph.register_package(root).unwrap();
            let root = graph.instantiate(root);

            for (name, bytes, linkage) in &self.libraries {
                if matches!(linkage, WasmLinkage::Component) {
                    let lib =
                        Package::from_bytes(name, None, bytes.to_vec(), graph.types_mut()).unwrap();
                    let lib = graph.register_package(lib).unwrap();
                    let lib = graph.instantiate(lib);
                    graph.set_instantiation_argument(root, name, lib).unwrap();
                }
            }

            component = graph
                .encode(EncodeOptions::default())
                .map_err(|e| miette!("CompositionGraph::encode failed: {e:?}"))?;
        }

        Ok(component)
    }
}
