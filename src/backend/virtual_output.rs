// SPDX-License-Identifier: GPL-3.0-only

//! Virtual outputs: outputs with no display behind them, created by clients through
//! ext-transient-output and shown only through capture (screen sharing, remote desktop,
//! head-mounted viewers).
//!
//! A virtual output is an ordinary `Output` to the rest of the compositor. Each backend
//! lists its virtual outputs in `all_outputs`, so output configuration (position, scale,
//! transform, enabling) applies to them exactly as to connected displays.
//!
//! Rendering is offscreen, on the renderer capture uses for outputs without a device of
//! their own (the primary GPU). It is driven by `schedule_render`, like for a display:
//! a client commit or a capture request arms a one-shot timer, at most one refresh
//! interval after the previous frame. The frame renders the output, completes pending
//! capture frames and sends frame callbacks; clients that keep drawing keep the output
//! rendering at its refresh rate, and an idle output costs nothing.

use std::{
    cell::RefCell,
    time::{Duration, Instant},
};

use calloop::{
    LoopHandle, RegistrationToken,
    timer::{TimeoutAction, Timer},
};
use cosmic_comp_config::output::comp::{OutputConfig, TransientOutputKey};
use smithay::{
    backend::{
        allocator::Fourcc,
        renderer::{
            Bind, ContextId, Offscreen, Renderer,
            damage::{OutputDamageTracker, RenderOutputResult},
            element::RenderElement,
            gles::{GlesRenderbuffer, GlesTexture},
        },
    },
    desktop::layer_map_for_output,
    output::{Mode, Output, PhysicalProperties, Scale, Subpixel},
    reexports::wayland_protocols::wp::presentation_time::server::wp_presentation_feedback,
    utils::{Size, Transform},
    wayland::presentation::Refresh,
};
use tracing::{info, warn};

use crate::{
    backend::render::{
        CursorMode, RendererRef, ScreenFilterStorage,
        element::{AsGlowRenderer, CosmicElement},
        render_output,
    },
    shell::{CosmicMappedRenderElement, WorkspaceRenderElement},
    state::{Common, State},
};

/// Largest size and refresh a client may ask for.
pub const MAX_SIZE: (i32, i32) = (7680, 4320);
pub const MIN_SIZE: (i32, i32) = (320, 200);

/// The virtual outputs of a backend.
#[derive(Debug, Default)]
pub struct VirtualOutputs {
    outputs: Vec<Output>,
}

impl VirtualOutputs {
    pub fn outputs(&self) -> impl Iterator<Item = &Output> {
        self.outputs.iter()
    }
}

/// What a client asked for when creating a virtual output.
#[derive(Debug, Clone)]
pub struct VirtualOutputSpec {
    pub size: (i32, i32),
    /// Refresh rate in mHz; frames are paced to it.
    pub refresh_mhz: i32,
    pub scale: f64,
    pub description: Option<String>,
    /// App id + sink tag (ext-transient-output), when the client gave both.
    pub key: Option<TransientOutputKey>,
}

impl VirtualOutputSpec {
    pub fn size_is_valid(size: (i32, i32)) -> bool {
        (MIN_SIZE.0..=MAX_SIZE.0).contains(&size.0) && (MIN_SIZE.1..=MAX_SIZE.1).contains(&size.1)
    }
}

/// Marks an `Output` as virtual and holds its configuration key, if any.
struct VirtualOutputMarker {
    key: Option<TransientOutputKey>,
}

/// Whether `output` is a virtual output.
pub fn is_virtual_output(output: &Output) -> bool {
    output.user_data().get::<VirtualOutputMarker>().is_some()
}

/// The app id + sink tag a client gave its virtual output, when it gave both.
pub fn transient_key(output: &Output) -> Option<TransientOutputKey> {
    output
        .user_data()
        .get::<VirtualOutputMarker>()
        .and_then(|marker| marker.key.clone())
}

/// Per-output render state, kept on the `Output` so rendering does not need to borrow the
/// backend that lists it.
struct RenderState {
    damage_tracker: OutputDamageTracker,
    screen_filter: ScreenFilterStorage,
    offscreen: Option<(ContextId<GlesTexture>, GlesRenderbuffer)>,
    timer: Option<RegistrationToken>,
    /// A frame is due in this event loop turn (idle callback queued).
    due_now: bool,
    /// The next point of the frame grid, like a display's next vblank.
    next_due: Option<Instant>,
    interval: Duration,
    loop_handle: LoopHandle<'static, State>,
}

/// Create a virtual output and add it to the desktop. Its configuration is applied by the
/// caller (stored placement, or where it was put here).
pub fn create(
    common: &mut Common,
    outputs: &mut VirtualOutputs,
    spec: &VirtualOutputSpec,
    position: (i32, i32),
) -> Output {
    let name = free_name(common);
    let output = Output::new(
        name.clone(),
        PhysicalProperties {
            size: (0, 0).into(),
            subpixel: Subpixel::Unknown,
            make: "COSMIC".into(),
            model: spec
                .description
                .clone()
                .unwrap_or_else(|| "Virtual output".into()),
            serial_number: String::new(),
        },
    );
    let mode = Mode {
        size: spec.size.into(),
        refresh: spec.refresh_mhz,
    };
    output.add_mode(mode);
    output.set_preferred(mode);
    output.change_current_state(
        Some(mode),
        Some(Transform::Normal),
        Some(Scale::Fractional(spec.scale)),
        Some(position.into()),
    );
    output
        .user_data()
        .insert_if_missing(|| VirtualOutputMarker {
            key: spec.key.clone(),
        });
    output.user_data().insert_if_missing(|| {
        RefCell::new(OutputConfig {
            mode: (spec.size, Some(spec.refresh_mhz as u32)),
            scale: spec.scale,
            position: (position.0.max(0) as u32, position.1.max(0) as u32),
            ..Default::default()
        })
    });
    output.user_data().insert_if_missing(|| {
        RefCell::new(RenderState {
            damage_tracker: OutputDamageTracker::from_output(&output),
            screen_filter: ScreenFilterStorage::default(),
            offscreen: None,
            timer: None,
            due_now: false,
            next_due: None,
            interval: Duration::from_secs_f64(1000.0 / spec.refresh_mhz.max(1) as f64),
            loop_handle: common.event_loop_handle.clone(),
        })
    });

    outputs.outputs.push(output.clone());
    common
        .output_configuration_state
        .add_heads(std::iter::once(&output));
    common.output_configuration_state.update();
    common.add_output(&output);
    layer_map_for_output(&output).arrange();
    info!(
        name,
        width = spec.size.0,
        height = spec.size.1,
        "Created a virtual output"
    );
    schedule_render(&output);
    output
}

/// Remove a virtual output from the desktop. `false` when `outputs` does not hold it.
pub fn destroy(common: &mut Common, outputs: &mut VirtualOutputs, output: &Output) -> bool {
    let Some(index) = outputs.outputs.iter().position(|o| o == output) else {
        return false;
    };
    outputs.outputs.remove(index);
    if let Some(state) = output.user_data().get::<RefCell<RenderState>>() {
        let mut state = state.borrow_mut();
        if let Some(token) = state.timer.take() {
            state.loop_handle.remove(token);
        }
        state.offscreen = None;
    }
    common
        .output_configuration_state
        .remove_heads(std::iter::once(output));
    common.output_configuration_state.update();
    common.remove_output(output);
    info!(name = output.name(), "Removed a virtual output");
    true
}

/// `Virtual-N` with the smallest N not in use by any output.
fn free_name(common: &Common) -> String {
    (1..)
        .map(|n| format!("Virtual-{n}"))
        .find(|name| {
            !common
                .output_configuration_state
                .outputs()
                .any(|o| &o.name() == name)
        })
        .expect("a free output name")
}

/// Render `output` at the next point of its frame grid, or in this event loop turn when
/// that point has passed. A frame already pending covers the request.
///
/// Frames follow a fixed grid of refresh intervals, like a display's vblanks: a late frame
/// does not push the next one a whole interval later, so the small delays of each frame
/// (GPU sync, the client's round trip) do not add up and a client that keeps up gets
/// every interval. A due frame renders from an idle callback rather than a zero-length
/// timer, which would fire only on a later turn of the event loop.
pub fn schedule_render(output: &Output) {
    let Some(state) = output.user_data().get::<RefCell<RenderState>>() else {
        return;
    };
    let mut state = state.borrow_mut();
    if state.timer.is_some() || state.due_now {
        return;
    }
    let delay = state
        .next_due
        .map(|due| due.saturating_duration_since(Instant::now()))
        .unwrap_or_default();
    let weak = output.downgrade();
    if delay.is_zero() {
        state.due_now = true;
        state.loop_handle.insert_idle(move |state| {
            if let Some(output) = weak.upgrade() {
                render_frame(state, &output);
            }
        });
        return;
    }
    let token = state
        .loop_handle
        .insert_source(Timer::from_duration(delay), move |_, _, state| {
            if let Some(output) = weak.upgrade() {
                render_frame(state, &output);
            }
            TimeoutAction::Drop
        });
    match token {
        Ok(token) => state.timer = Some(token),
        Err(err) => warn!(?err, "Failed to schedule a virtual output frame"),
    }
}

/// Render one frame of `output`, complete its pending capture frames and send frame
/// callbacks to the clients shown on it.
fn render_frame(state: &mut State, output: &Output) {
    let Some(render_state) = output.user_data().get::<RefCell<RenderState>>() else {
        return;
    };
    {
        let mut render_state = render_state.borrow_mut();
        render_state.timer = None;
        render_state.due_now = false;
        // Advance the grid: the next point after this one, or a fresh grid from now when
        // the output was idle for longer than an interval.
        let now = Instant::now();
        let interval = render_state.interval;
        render_state.next_due = Some(match render_state.next_due {
            Some(due) if now < due + interval => due + interval,
            _ => now + interval,
        });
    }
    if !state.common.shell.read().outputs().any(|o| o == output) {
        // Disabled through output configuration: nothing to show.
        return;
    }

    let common = &mut state.common;
    let renderer = state
        .backend
        .offscreen_renderer(|kms| *kms.primary_node.read().unwrap());
    let result = match renderer {
        Ok(RendererRef::Glow(renderer)) => render_with(renderer, common, output),
        Ok(RendererRef::GlMulti(mut renderer)) => render_with(&mut renderer, common, output),
        Err(err) => {
            warn!(?err, "No renderer for virtual output {}", output.name());
            return;
        }
    };

    match result {
        Ok((has_damage, states)) => {
            state.common.send_frames(output, None);
            if has_damage {
                let refresh = output
                    .current_mode()
                    .map(|mode| {
                        Refresh::Fixed(Duration::from_secs_f64(1000.0 / mode.refresh as f64))
                    })
                    .unwrap_or(Refresh::Unknown);
                state
                    .common
                    .shell
                    .read()
                    .take_presentation_feedback(output, &states)
                    .presented(
                        state.common.clock.now(),
                        refresh,
                        0,
                        wp_presentation_feedback::Kind::empty(),
                    );
            }
        }
        Err(err) => warn!(?err, "Failed to render virtual output {}", output.name()),
    }
}

/// Render `output` into its offscreen buffer with `renderer`. Returns whether the frame
/// had damage, and the render element states for presentation feedback.
fn render_with<R>(
    renderer: &mut R,
    common: &mut Common,
    output: &Output,
) -> anyhow::Result<(
    bool,
    smithay::backend::renderer::element::RenderElementStates,
)>
where
    R: AsGlowRenderer + Offscreen<GlesRenderbuffer> + Bind<GlesRenderbuffer>,
    R::TextureId: Send + Clone + 'static,
    CosmicElement<R>: RenderElement<R>,
    CosmicMappedRenderElement<R>: RenderElement<R>,
    WorkspaceRenderElement<R>: RenderElement<R>,
{
    let render_state = output
        .user_data()
        .get::<RefCell<RenderState>>()
        .expect("virtual output render state");
    let mut render_state = render_state.borrow_mut();
    let RenderState {
        damage_tracker,
        screen_filter,
        offscreen,
        ..
    } = &mut *render_state;

    let size: Size<i32, smithay::utils::Buffer> = output
        .current_mode()
        .map(|mode| mode.size.to_logical(1).to_buffer(1, Transform::Normal))
        .ok_or_else(|| anyhow::anyhow!("virtual output without a mode"))?;
    let context = renderer.glow_renderer().context_id();
    offscreen.take_if(|(id, buffer)| *id != context || buffer.size() != size);
    let mut age = 1;
    if offscreen.is_none() {
        let buffer = Offscreen::<GlesRenderbuffer>::create_buffer(renderer, Fourcc::Abgr8888, size)
            .map_err(|err| anyhow::anyhow!("offscreen buffer: {err:?}"))?;
        *offscreen = Some((context, buffer));
        age = 0;
    }
    let (_, buffer) = offscreen.as_mut().unwrap();
    let mut target = renderer
        .bind(buffer)
        .map_err(|err| anyhow::anyhow!("binding the offscreen buffer: {err:?}"))?;
    let RenderOutputResult { damage, states, .. } = render_output(
        None,
        renderer,
        &mut target,
        damage_tracker,
        age,
        &common.shell,
        common.clock.now(),
        output,
        CursorMode::All,
        screen_filter,
        &common.event_loop_handle,
    )
    .map_err(|err| anyhow::anyhow!("{err:?}"))?;
    Ok((damage.is_some(), states))
}

/// Apply a new screen filter (night light, color filters) to every virtual output.
pub fn update_screen_filter(outputs: &VirtualOutputs, filter: &crate::config::ScreenFilter) {
    for output in outputs.outputs() {
        if let Some(state) = output.user_data().get::<RefCell<RenderState>>() {
            state.borrow_mut().screen_filter.filter = filter.clone();
        }
        schedule_render(output);
    }
}
