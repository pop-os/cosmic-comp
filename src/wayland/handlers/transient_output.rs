// SPDX-License-Identifier: GPL-3.0-only

use cosmic_comp_config::output::comp::{TransformDef, TransientOutputKey};
use smithay::{output::Output, utils::Rectangle};
use tracing::{info, warn};

use crate::{
    backend::virtual_output::{self, VirtualOutputSpec},
    state::State,
    utils::prelude::*,
    wayland::protocols::{
        output_configuration::output_global_name,
        transient_output::{
            TransientOutputHandler, TransientOutputManagerState, TransientOutputRequest,
            delegate_transient_output,
        },
    },
};

/// Size when the client sets none (the protocol leaves it to compositor policy).
const DEFAULT_SIZE: (i32, i32) = (1920, 1080);
/// Virtual outputs are paced at this rate: the protocol has no refresh rate.
const REFRESH_MHZ: i32 = 60_000;

impl TransientOutputHandler for State {
    fn transient_output_state(&mut self) -> &mut TransientOutputManagerState {
        &mut self.common.transient_output_state
    }

    fn create_transient_output(&mut self, request: &TransientOutputRequest) -> Option<Output> {
        let size = request.size.unwrap_or(DEFAULT_SIZE);
        if !VirtualOutputSpec::size_is_valid(size) {
            warn!(?size, "Denying a transient output of unsupported size");
            return None;
        }
        let key = request
            .app_id
            .clone()
            .filter(|s| !s.is_empty())
            .zip(request.sink_tag.clone().filter(|s| !s.is_empty()))
            .map(|(app_id, sink_tag)| TransientOutputKey { app_id, sink_tag });
        let spec = VirtualOutputSpec {
            size,
            refresh_mhz: REFRESH_MHZ,
            scale: request
                .scale120
                .map(|s| s as f64 / 120.0)
                .filter(|s| (0.5..=4.0).contains(s))
                .unwrap_or(1.0),
            description: request.description.clone().filter(|s| !s.is_empty()),
            key,
        };

        // Beside the rightmost output for a start; a stored placement replaces it below.
        let position = self
            .common
            .shell
            .read()
            .outputs()
            .map(|o| o.geometry())
            .max_by_key(|g| g.loc.x + g.size.w)
            .map_or((0, 0), |g| (g.loc.x + g.size.w, g.loc.y));

        let outputs = self.backend.virtual_outputs_mut()?;
        let output = virtual_output::create(&mut self.common, outputs, &spec, position);
        self.restore_virtual_output_placement(&output);
        Some(output)
    }

    fn reconfigure_transient_output(
        &mut self,
        output: &Output,
        current: &TransientOutputRequest,
        request: &TransientOutputRequest,
    ) -> bool {
        // Only the description may change in place for now. A new size or scale needs a
        // re-created output; a new app id or tag would change which stored configuration
        // the output belongs to.
        let same = request.size == current.size
            && request.scale120 == current.scale120
            && request.app_id == current.app_id
            && request.sink_tag == current.sink_tag;
        if !same {
            info!(
                name = output.name(),
                "Refusing to reconfigure a transient output beyond its description"
            );
        }
        same
    }

    fn destroy_transient_output(&mut self, output: &Output) {
        let removed = match self.backend.virtual_outputs_mut() {
            Some(outputs) => virtual_output::destroy(&mut self.common, outputs, output),
            None => false,
        };
        if !removed {
            warn!(
                "Transient output {} was already gone when its client released it",
                output.name()
            );
        }
    }

    fn transient_output_global_name(&mut self, output: &Output) -> Option<u32> {
        output_global_name(output)
    }
}

impl State {
    /// Give a new virtual output its stored position, rotation and scale for the current
    /// outputs, unless that would overlap another output. Its size stays what the client
    /// asked for, and no other output is changed: virtual outputs are only ever added to
    /// the desk. The result is stored for the current set of outputs.
    fn restore_virtual_output_placement(&mut self, output: &Output) {
        let outputs = self
            .common
            .output_configuration_state
            .outputs()
            .collect::<Vec<_>>();
        if let Some(stored) = self
            .common
            .config
            .stored_virtual_output_config(outputs.iter().cloned(), output)
        {
            let (w, h) = output.config().mode.0;
            let rotated = matches!(
                stored.transform,
                TransformDef::_90
                    | TransformDef::_270
                    | TransformDef::Flipped90
                    | TransformDef::Flipped270
            );
            let (w, h) = if rotated { (h, w) } else { (w, h) };
            let scale = if stored.scale > 0.0 {
                stored.scale
            } else {
                1.0
            };
            let size = (
                (w as f64 / scale).round() as i32,
                (h as f64 / scale).round() as i32,
            );
            let at = Rectangle::new(
                (stored.position.0 as i32, stored.position.1 as i32).into(),
                size.into(),
            );
            let clear = outputs
                .iter()
                .filter(|o| *o != output)
                .all(|o| !o.geometry().as_logical().overlaps(at));
            if clear {
                let backup = output.config().clone();
                {
                    let mut config = output.config_mut();
                    config.position = stored.position;
                    config.transform = stored.transform;
                    config.scale = scale;
                }
                let res = self.backend.lock().apply_config_for_outputs(
                    false,
                    &self.common.event_loop_handle,
                    self.common.config.dynamic_conf.screen_filter(),
                    self.common.shell.clone(),
                    &mut self.common.workspace_state.update(),
                    &self.common.xdg_activation_state,
                    self.common.startup_done.clone(),
                    &self.common.clock,
                );
                if let Err(err) = res {
                    warn!(?err, "Could not restore a virtual output's placement");
                    *output.config_mut() = backup;
                }
                self.common.refresh();
            } else {
                info!(
                    name = output.name(),
                    "Stored placement now overlaps another output; leaving it beside them"
                );
            }
        }
        self.common
            .config
            .write_outputs(self.common.output_configuration_state.outputs());
    }
}

delegate_transient_output!(State);
