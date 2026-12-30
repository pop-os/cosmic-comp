// SPDX-License-Identifier: GPL-3.0-only

use std::{borrow::Borrow, sync::Mutex};

use indexmap::IndexMap;

use smithay::{
    backend::{
        allocator::{Fourcc, Modifier},
        egl::EGLDevice,
        renderer::{
            Bind, ExportMem, Offscreen, buffer_dimensions,
            damage::OutputDamageTracker,
            gles::{Capability, GlesError, GlesRenderbuffer, GlesRenderer},
            glow::GlowRenderer,
            utils::with_renderer_surface_state,
        },
    },
    desktop::{PopupManager, space::SpaceElement},
    input::{Seat, pointer::PointerHandle},
    output::Output,
    reexports::wayland_server::protocol::{
        wl_pointer::WlPointer, wl_shm::Format as ShmFormat, wl_surface::WlSurface,
    },
    utils::{Buffer as BufferCoords, IsAlive, Point, Rectangle, Size, Transform},
    wayland::{
        compositor::get_parent,
        dmabuf::get_dmabuf,
        image_capture_source::ImageCaptureSource,
        image_copy_capture::{
            BufferConstraints, CaptureFailureReason, CursorSession, CursorSessionRef,
            DmabufConstraints, Frame, FrameRef, ImageCopyCaptureHandler, ImageCopyCaptureState,
            Session, SessionRef,
        },
        seat::WaylandFocus,
    },
};

use crate::{
    shell::{CosmicSurface, CursorGeometry, Shell},
    state::{BackendData, State},
    utils::prelude::{
        OutputExt, PointExt, PointGlobalExt, PointLocalExt, RectExt, RectLocalExt, SeatExt,
    },
    wayland::{
        handlers::xdg_shell::popup::get_popup_toplevel,
        protocols::image_capture_source::ImageCaptureSourceKind,
    },
};

mod render;
mod user_data;
pub use self::render::*;
use self::user_data::*;
pub use self::user_data::{
    FrameHolder, ImageCopySessions, SessionData, SessionHolder, mark_output_changed,
    mark_output_rendered,
};

fn default_cursor_size() -> Size<i32, BufferCoords> {
    Size::new(64, 64)
}

fn seat_for_wl_pointer<'a>(shell: &'a Shell, pointer: &WlPointer) -> Option<&'a Seat<State>> {
    let pointer_handle = PointerHandle::<State>::from_resource(pointer)?;
    shell
        .seats
        .iter()
        .find(|seat| seat.get_pointer().is_some_and(|p| p == pointer_handle))
}

pub fn cursor_capture_constraints(cursor_geometry: Option<CursorGeometry>) -> BufferConstraints {
    let size = if let Some(cursor_geometry) = cursor_geometry {
        let mut size = cursor_geometry.geometry.size;
        // Client shouldn't try to allocate 0x0 buffer
        if size == Size::new(0, 0) {
            size = Size::new(1, 1);
        }
        size
    } else {
        default_cursor_size()
    };
    BufferConstraints {
        size,
        shm: vec![ShmFormat::Argb8888],
        dma: None,
    }
}

impl ImageCopyCaptureHandler for State {
    fn image_copy_capture_state(&mut self) -> &mut ImageCopyCaptureState {
        &mut self.common.image_copy_capture_state
    }

    fn capture_constraints(&mut self, source: &ImageCaptureSource) -> Option<BufferConstraints> {
        match ImageCaptureSourceKind::from_source(source) {
            ImageCaptureSourceKind::Output(weak) => weak
                .upgrade()
                .and_then(|output| constraints_for_output(&output, &mut self.backend)),
            ImageCaptureSourceKind::Workspace(handle) => {
                let shell = self.common.shell.read();
                let output = shell.workspaces.space_for_handle(&handle)?.output();
                constraints_for_output(output, &mut self.backend)
            }
            ImageCaptureSourceKind::Toplevel(window) => {
                if let Some(window) = window.upgrade() {
                    constraints_for_toplevel(&window, &mut self.backend)
                } else {
                    None
                }
            }
            ImageCaptureSourceKind::Destroyed => None,
        }
    }

    fn cursor_capture_constraints(
        &mut self,
        _source: &ImageCaptureSource,
        pointer: &WlPointer,
    ) -> Option<BufferConstraints> {
        let shell = self.common.shell.read();
        let seat = seat_for_wl_pointer(&shell, pointer)?;
        let cursor_geometry = seat.cursor_geometry((0.0, 0.0), self.common.clock.now());
        Some(cursor_capture_constraints(cursor_geometry))
    }

    fn new_session(&mut self, session: Session) {
        match ImageCaptureSourceKind::from_source(&session.source()) {
            ImageCaptureSourceKind::Output(weak) => {
                let Some(mut output) = weak.upgrade() else {
                    session.stop();
                    return;
                };

                session.user_data().insert_if_missing_threadsafe(|| {
                    Mutex::new(SessionUserData::new(OutputDamageTracker::from_output(
                        &output,
                    )))
                });

                output.add_session(session);
            }
            ImageCaptureSourceKind::Workspace(handle) => {
                let mut shell = self.common.shell.write();
                let Some(workspace) = shell.workspaces.space_for_handle_mut(&handle) else {
                    session.stop();
                    return;
                };

                session.user_data().insert_if_missing_threadsafe(|| {
                    Mutex::new(SessionUserData::new(OutputDamageTracker::from_output(
                        workspace.output(),
                    )))
                });
                workspace.add_session(session);
            }
            ImageCaptureSourceKind::Toplevel(toplevel) => {
                let Some(mut toplevel) = toplevel.upgrade() else {
                    session.stop();
                    return;
                };

                let size = toplevel.geometry().size.to_physical(1);
                session.user_data().insert_if_missing_threadsafe(|| {
                    Mutex::new(SessionUserData::new(OutputDamageTracker::new(
                        size,
                        1.0,
                        Transform::Normal,
                    )))
                });
                toplevel.add_session(session);
            }
            ImageCaptureSourceKind::Destroyed => {
                session.stop();
            }
        }
    }

    fn new_cursor_session(&mut self, session: CursorSession) {
        let (pointer_loc, pointer_size, hotspot) = {
            let shell = self.common.shell.read();
            if let Some(seat) = seat_for_wl_pointer(&shell, &session.pointer()) {
                let pointer = seat.get_pointer().unwrap();
                let pointer_loc = pointer.current_location().to_i32_round().as_global();

                let (pointer_size, hotspot) = if let Some(CursorGeometry { geometry, hotspot }) =
                    seat.cursor_geometry((0.0, 0.0), self.common.clock.now())
                {
                    (geometry.size, hotspot)
                } else {
                    (default_cursor_size(), Point::from((0, 0)))
                };

                (pointer_loc, pointer_size, hotspot)
            } else {
                (Point::new(0, 0), default_cursor_size(), Point::from((0, 0)))
            }
        };

        session.user_data().insert_if_missing_threadsafe(|| {
            Mutex::new(SessionUserData::new(OutputDamageTracker::new(
                pointer_size.to_logical(1, Transform::Normal).to_physical(1),
                1.0,
                Transform::Normal,
            )))
        });

        match ImageCaptureSourceKind::from_source(&session.source()) {
            ImageCaptureSourceKind::Output(weak) => {
                let Some(mut output) = weak.upgrade() else {
                    return;
                };

                if output.geometry().contains(pointer_loc) {
                    let buffer_pos = pointer_loc
                        .to_local(&output)
                        .as_logical()
                        .to_f64()
                        .to_buffer(
                            output.current_scale().fractional_scale(),
                            output.current_transform(),
                            &output
                                .current_mode()
                                .map(|mode| {
                                    mode.size
                                        .to_f64()
                                        .to_logical(output.current_scale().fractional_scale())
                                })
                                .unwrap_or(Size::from((0.0, 0.0))),
                        )
                        .to_i32_round();
                    session.set_cursor_hotspot(hotspot);
                    session.set_cursor_pos(Some(buffer_pos));
                }

                output.add_cursor_session(session);
            }
            ImageCaptureSourceKind::Workspace(handle) => {
                let mut shell = self.common.shell.write();
                let Some(workspace) = shell.workspaces.space_for_handle_mut(&handle) else {
                    return;
                };

                let output = workspace.output().clone();
                if output.geometry().contains(pointer_loc) {
                    let buffer_pos = pointer_loc
                        .to_local(&output)
                        .as_logical()
                        .to_f64()
                        .to_buffer(
                            output.current_scale().fractional_scale(),
                            output.current_transform(),
                            &output
                                .current_mode()
                                .map(|mode| {
                                    mode.size
                                        .to_f64()
                                        .to_logical(output.current_scale().fractional_scale())
                                })
                                .unwrap_or(Size::from((0.0, 0.0))),
                        )
                        .to_i32_round();
                    session.set_cursor_hotspot(hotspot);
                    session.set_cursor_pos(Some(buffer_pos));
                }

                workspace.add_cursor_session(session);
            }
            ImageCaptureSourceKind::Toplevel(toplevel) => {
                let Some(mut toplevel) = toplevel.upgrade() else {
                    return;
                };

                let shell = self.common.shell.read();
                if let Some(element) = shell.element_for_surface(&toplevel)
                    && element.has_active_window(&toplevel)
                    && let Some(workspace) = shell.space_for(element)
                    && let Some(geometry) = workspace.element_geometry(element)
                {
                    let mut surface_geo = element.active_window_geometry().as_local();
                    surface_geo.loc += geometry.loc;
                    let global_geo = surface_geo.to_global(workspace.output());
                    if global_geo.contains(pointer_loc) {
                        let buffer_pos = (pointer_loc - global_geo.loc).as_logical().to_buffer(
                            1,
                            Transform::Normal,
                            &toplevel.geometry().size,
                        );
                        session.set_cursor_hotspot(hotspot);
                        session.set_cursor_pos(Some(buffer_pos));
                    }
                }

                toplevel.add_cursor_session(session);
            }
            ImageCaptureSourceKind::Destroyed => {
                session.stop();
            }
        }
    }

    fn frame(&mut self, session: &SessionRef, frame: Frame) {
        match ImageCaptureSourceKind::from_source(&session.source()) {
            ImageCaptureSourceKind::Output(weak) => {
                let Some(mut output) = weak.upgrade() else {
                    return;
                };

                let mode = output
                    .current_mode()
                    .map(|mode| mode.size.to_logical(1).to_buffer(1, Transform::Normal));
                if mode != buffer_dimensions(&frame.buffer()) {
                    let Some(constraints) = constraints_for_output(&output, &mut self.backend)
                    else {
                        output.remove_session(session);
                        return;
                    };
                    session.update_constraints(constraints);
                    if let Some(data) = session.user_data().get::<SessionData>() {
                        *data.lock().unwrap() =
                            SessionUserData::new(OutputDamageTracker::from_output(&output));
                    }
                    frame.fail(CaptureFailureReason::BufferConstraints);
                    return;
                }

                output.add_frame(session.clone(), frame);
                self.backend.schedule_render(&output);
            }
            ImageCaptureSourceKind::Workspace(handle) => {
                render_workspace_to_buffer(self, session, frame, handle)
            }
            ImageCaptureSourceKind::Toplevel(toplevel) => {
                let Some(toplevel) = toplevel.upgrade() else {
                    return;
                };

                render_window_to_buffer(self, session, frame, &toplevel)
            }
            ImageCaptureSourceKind::Destroyed => {
                frame.fail(CaptureFailureReason::Stopped);
            }
        }
    }

    fn cursor_frame(&mut self, session: &CursorSessionRef, frame: Frame) {
        if !session.has_cursor() {
            frame.success(Transform::Normal, Vec::new(), self.common.clock.now());
            return;
        }

        let shell = self.common.shell.read();
        if let Some(seat) = seat_for_wl_pointer(&shell, &session.pointer()).cloned() {
            drop(shell);
            render_cursor_to_buffer(self, session, frame, &seat);
        }
    }

    fn frame_aborted(&mut self, frame: FrameRef) {
        for session in self.common.image_copy_capture_state.sessions() {
            if let Some(data) = session.user_data().get::<SessionData>() {
                data.lock().unwrap().pending.take_if(|f| *f == frame);
            }
        }

        let shell = self.common.shell.read();
        for mut output in shell.outputs().cloned() {
            output.remove_frame(&frame);
        }
    }

    fn session_destroyed(&mut self, session: SessionRef) {
        if let Some(data) = session.user_data().get::<SessionData>() {
            data.lock().unwrap().pending.take();
        }

        match ImageCaptureSourceKind::from_source(&session.source()) {
            ImageCaptureSourceKind::Output(weak) => {
                if let Some(mut output) = weak.upgrade() {
                    output.remove_session(&session);
                }
            }
            ImageCaptureSourceKind::Workspace(handle) => {
                if let Some(workspace) = self
                    .common
                    .shell
                    .write()
                    .workspaces
                    .space_for_handle_mut(&handle)
                {
                    workspace.remove_session(&session)
                }
            }
            ImageCaptureSourceKind::Toplevel(toplevel) => {
                if let Some(mut toplevel) = toplevel.upgrade() {
                    toplevel.remove_session(&session);
                }
            }
            ImageCaptureSourceKind::Destroyed => {}
        }
    }

    fn cursor_session_destroyed(&mut self, session: CursorSessionRef) {
        match ImageCaptureSourceKind::from_source(&session.source()) {
            ImageCaptureSourceKind::Output(weak) => {
                if let Some(mut output) = weak.upgrade() {
                    output.remove_cursor_session(&session);
                }
            }
            ImageCaptureSourceKind::Workspace(handle) => {
                if let Some(workspace) = self
                    .common
                    .shell
                    .write()
                    .workspaces
                    .space_for_handle_mut(&handle)
                {
                    workspace.remove_cursor_session(&session)
                }
            }
            ImageCaptureSourceKind::Toplevel(toplevel) => {
                if let Some(mut toplevel) = toplevel.upgrade() {
                    toplevel.remove_cursor_session(&session)
                }
            }
            ImageCaptureSourceKind::Destroyed => {}
        }
    }
}

fn has_pending_frame(session: &SessionRef) -> bool {
    session
        .user_data()
        .get::<SessionData>()
        .is_some_and(|data| data.lock().unwrap().pending.is_some())
}

fn mark_session_changed(session: &SessionRef) {
    if let Some(data) = session.user_data().get::<SessionData>() {
        data.lock().unwrap().changed = true;
    }
}

/// Have frames waiting on a source containing `surface` be checked again.
///
/// This includes windows on invisible workspaces, which don't cause any output to be rendered.
pub fn mark_surface_changed(
    state: &ImageCopyCaptureState,
    popups: &PopupManager,
    shell: &Shell,
    surface: &WlSurface,
) {
    let pending = state
        .sessions()
        .iter()
        .filter(|session| has_pending_frame(session))
        .collect::<Vec<_>>();
    if pending.is_empty() {
        return;
    }

    let mut root = surface.clone();
    while let Some(parent) = get_parent(&root) {
        root = parent;
    }
    // Popups are part of workspaces, but not of the capture of their window
    let popup_parent = popups
        .find_popup(&root)
        .and_then(|popup| get_popup_toplevel(&popup));
    let workspace = shell.workspace_for_surface(popup_parent.as_ref().unwrap_or(&root));

    for session in pending {
        let changed = match ImageCaptureSourceKind::from_source(&session.source()) {
            ImageCaptureSourceKind::Workspace(handle) => {
                workspace.as_ref().is_some_and(|(h, _)| *h == handle)
            }
            ImageCaptureSourceKind::Toplevel(toplevel) => {
                popup_parent.is_none()
                    && toplevel
                        .upgrade()
                        .is_some_and(|toplevel| toplevel.wl_surface().as_deref() == Some(&root))
            }
            ImageCaptureSourceKind::Output(_) | ImageCaptureSourceKind::Destroyed => false,
        };
        if changed {
            mark_session_changed(session);
        }
    }
}

/// Have all frames waiting on a workspace be checked again
pub fn mark_workspaces_changed(state: &ImageCopyCaptureState) {
    for session in state.sessions() {
        if matches!(
            ImageCaptureSourceKind::from_source(&session.source()),
            ImageCaptureSourceKind::Workspace(_)
        ) {
            mark_session_changed(session);
        }
    }
}

/// Answer waiting frames, whose source was marked as changed.
///
/// Must not be called with the shell locked.
pub fn update_pending_frames(state: &mut State) {
    let changed_outputs = state
        .common
        .shell
        .read()
        .outputs()
        .filter(|output| take_output_changed(output))
        .cloned()
        .collect::<Vec<_>>();
    let pending = state
        .common
        .image_copy_capture_state
        .sessions()
        .iter()
        .filter(|session| has_pending_frame(session))
        .cloned()
        .collect::<Vec<_>>();

    for session in pending {
        // `None` if the source is gone
        let output_changed = match ImageCaptureSourceKind::from_source(&session.source()) {
            ImageCaptureSourceKind::Workspace(handle) => state
                .common
                .shell
                .read()
                .workspaces
                .space_for_handle(&handle)
                .map(|workspace| changed_outputs.contains(workspace.output())),
            ImageCaptureSourceKind::Toplevel(toplevel) => toplevel
                .upgrade()
                .filter(|toplevel| toplevel.alive())
                .map(|_| session.draw_cursor() && !changed_outputs.is_empty()),
            ImageCaptureSourceKind::Output(_) | ImageCaptureSourceKind::Destroyed => None,
        };

        let frame = {
            let mut data = session
                .user_data()
                .get::<SessionData>()
                .unwrap()
                .lock()
                .unwrap();
            if !data.changed && output_changed == Some(false) {
                continue;
            }
            data.changed = false;
            data.pending.take()
        };
        let Some(frame) = frame else {
            continue;
        };

        if output_changed.is_some() {
            // Goes back to waiting, if there turns out to be no damage
            state.frame(&session, frame);
        } else {
            frame.fail(CaptureFailureReason::Stopped);
        }
    }
}

fn constraints_for_output(output: &Output, backend: &mut BackendData) -> Option<BufferConstraints> {
    let mode = match output.current_mode() {
        Some(mode) => mode.size.to_logical(1).to_buffer(1, Transform::Normal),
        None => {
            return None;
        }
    };

    let mut renderer = backend
        .offscreen_renderer(|kms| {
            kms.target_node_for_output(output)
                .or(*kms.primary_node.read().unwrap())
        })
        .unwrap();
    Some(constraints_for_renderer(mode, renderer.as_mut()))
}

fn constraints_for_toplevel(
    surface: &CosmicSurface,
    backend: &mut BackendData,
) -> Option<BufferConstraints> {
    let size = surface.geometry().size.to_buffer(1, Transform::Normal);
    let wl_surface = surface.wl_surface()?;

    let mut renderer = backend
        .offscreen_renderer(|kms| {
            let dma_node = with_renderer_surface_state(&wl_surface, |state| {
                let buffer = state.buffer()?;
                let dmabuf = get_dmabuf(buffer).ok()?;
                dmabuf.node()
            })
            .flatten();

            dma_node.or(*kms.primary_node.read().unwrap())
        })
        .unwrap();

    Some(constraints_for_renderer(size, renderer.as_mut()))
}

fn constraints_for_renderer(
    size: Size<i32, BufferCoords>,
    renderer: &mut GlowRenderer,
) -> BufferConstraints {
    let mut constraints = BufferConstraints {
        size,
        shm: shm_formats(supports_bgra_readback(renderer)),
        dma: None,
    };

    if (renderer as &dyn Borrow<GlesRenderer>)
        .borrow()
        .capabilities()
        .contains(&Capability::_10Bit)
    {
        constraints
            .shm
            .extend([ShmFormat::Abgr2101010, ShmFormat::Xbgr2101010]);
    }

    if let Some(node) = EGLDevice::device_for_display(renderer.egl_context().display())
        .ok()
        .and_then(|device| device.try_get_render_node().ok().flatten())
    {
        let mut formats = renderer
            .egl_context()
            .dmabuf_render_formats()
            .iter()
            .fold(
                IndexMap::<Fourcc, Vec<Modifier>>::new(),
                |mut map, format| {
                    map.entry(format.code).or_default().push(format.modifier);
                    map
                },
            )
            .into_iter()
            .collect::<Vec<_>>();
        formats.sort_by_key(|(code, _)| !is_preferred_capture_format(*code));
        constraints.dma = Some(DmabufConstraints { node, formats });
    }

    constraints
}

/// 8-bit shm formats in order of preference, like the dmabuf formats. Portals
/// pass this order on to PipeWire, where it can decide the negotiated format.
fn shm_formats(bgra_readback: bool) -> Vec<ShmFormat> {
    let mut formats = Vec::new();
    if bgra_readback {
        formats.extend([ShmFormat::Argb8888, ShmFormat::Xrgb8888]);
    }
    formats.extend([ShmFormat::Abgr8888, ShmFormat::Xbgr8888]);
    formats
}

fn supports_bgra_readback(renderer: &mut GlowRenderer) -> bool {
    struct BgraReadback(bool);

    if let Some(cached) = renderer.egl_context().user_data().get::<BgraReadback>() {
        return cached.0;
    }

    // Texture import support alone does not guarantee BGRA framebuffer readback.
    let mut probe = || -> Result<(), GlesError> {
        let size = Size::from((1, 1));
        let mut buffer: GlesRenderbuffer = renderer.create_buffer(Fourcc::Argb8888, size)?;
        let target = renderer.bind(&mut buffer)?;
        let mapping =
            renderer.copy_framebuffer(&target, Rectangle::from_size(size), Fourcc::Argb8888)?;
        renderer.map_texture(&mapping)?;
        Ok(())
    };
    let supported = probe().is_ok();
    renderer
        .egl_context()
        .user_data()
        .insert_if_missing_threadsafe(|| BgraReadback(supported));
    supported
}

/// Formats most screencast consumers handle natively, offered first. WebRTC, for
/// example, swaps RGBA frames to BGRA on the CPU for every captured frame.
fn is_preferred_capture_format(code: Fourcc) -> bool {
    matches!(code, Fourcc::Argb8888 | Fourcc::Xrgb8888)
}

#[cfg(test)]
mod test {
    use super::{ShmFormat, shm_formats};

    #[test]
    fn bgra_ordered_shm_formats_are_offered_first() {
        assert_eq!(
            shm_formats(true),
            [
                ShmFormat::Argb8888,
                ShmFormat::Xrgb8888,
                ShmFormat::Abgr8888,
                ShmFormat::Xbgr8888,
            ]
        );
    }

    #[test]
    fn bgra_ordered_shm_formats_need_bgra_readback() {
        assert_eq!(
            shm_formats(false),
            [ShmFormat::Abgr8888, ShmFormat::Xbgr8888]
        );
    }
}
