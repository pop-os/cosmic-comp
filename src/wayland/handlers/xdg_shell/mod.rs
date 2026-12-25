// SPDX-License-Identifier: GPL-3.0-only

use crate::{
    shell::{
        CosmicSurface, ModalBehavior, PendingWindow,
        focus::target::KeyboardFocusTarget,
        grabs::{GrabType, ReleaseMode},
    },
    utils::prelude::*,
};
use smithay::{
    backend::input::InputTime,
    desktop::{
        PopupGrab, PopupKeyboardGrab, PopupKind, PopupPointerGrab, PopupUngrabStrategy,
        WindowSurfaceType, find_popup_root_surface,
    },
    input::{Seat, pointer::Focus},
    output::Output,
    reexports::{
        wayland_protocols::xdg::shell::server::xdg_toplevel,
        wayland_server::protocol::{wl_output::WlOutput, wl_seat::WlSeat, wl_surface::WlSurface},
    },
    utils::{Logical, Point, Serial},
    wayland::{
        compositor::{add_blocker, with_states},
        input_method::InputMethodSeat,
        seat::WaylandFocus,
        shell::xdg::{
            Configure, PopupSurface, PositionerState, SurfaceCachedState, ToplevelSurface,
            XdgShellHandler, XdgShellState,
            dialog::{ToplevelDialogHint, XdgDialogHandler},
        },
    },
};
use smithay::{desktop::layer_map_for_output, input::tablet::TabletSeatTrait};
use std::cell::Cell;
use tracing::warn;

use super::compositor::client_compositor_state;

pub mod popup;

pub type PopupGrabData = Cell<Option<PopupGrab<State>>>;

impl XdgShellHandler for State {
    fn xdg_shell_state(&mut self) -> &mut XdgShellState {
        &mut self.common.xdg_shell_state
    }

    fn ack_configure(&mut self, surface: WlSurface, configure: Configure) {
        let Configure::Toplevel(configure) = configure else {
            return;
        };

        let blockers = self
            .common
            .shell
            .read()
            .workspaces
            .spaces()
            .flat_map(|w| w.tiling_layer.blockers_for(&surface, configure.serial))
            .cloned()
            .collect::<Vec<_>>();

        for blocker in blockers {
            add_blocker(&surface, blocker);
        }
    }

    fn new_toplevel(&mut self, surface: ToplevelSurface) {
        let mut shell = self.common.shell.write();
        let seat = shell.seats.last_active().clone();

        if !shell.pending_windows.iter().any(|w| w.surface == surface) {
            let surface = CosmicSurface::from(surface);
            shell.pending_windows.push(PendingWindow {
                surface,
                seat,
                fullscreen: None,
                minimized: false,
                maximized: false,
                sticky: false,
            })
        }
        // We will position the window after the first commit, when we know its size hints
    }

    fn new_popup(&mut self, surface: PopupSurface, positioner: PositionerState) {
        surface.with_pending_state(|state| {
            state.geometry = positioner.get_geometry();
            state.positioner = positioner;
        });

        if surface.get_parent_surface().is_some() {
            // let other shells deal with their popups
            self.common
                .shell
                .read()
                .unconstrain_popup(&PopupKind::from(surface.clone()));

            if let Err(err) = surface.send_configure() {
                warn!("Unable to configure popup. {err:?}",);
            } else {
                self.common
                    .popups
                    .track_popup(PopupKind::from(surface))
                    .unwrap();
            }
        }
    }

    fn grab(&mut self, surface: PopupSurface, seat: WlSeat, serial: Serial) {
        let seat = Seat::from_resource(&seat).unwrap();
        let kind = PopupKind::Xdg(surface);
        let maybe_root = find_popup_root_surface(&kind).ok();
        if maybe_root.is_none() {
            tracing::warn!("No root surface found for popup grab.");
            return;
        }
        let maybe_root: Option<KeyboardFocusTarget> = maybe_root.and_then(|root| {
            let shell = self.common.shell.read();
            shell
                .element_for_surface(&root)
                .map(|r| r.clone().into())
                .or_else(|| {
                    shell.outputs().find_map(|o| {
                        layer_map_for_output(o)
                            .layer_for_surface(&root, WindowSurfaceType::ALL)
                            .cloned()
                            .map(KeyboardFocusTarget::LayerSurface)
                    })
                })
        });

        if let Some(root) = maybe_root {
            let target = root;
            let ret = self.common.popups.grab_popup(target, kind, &seat, serial);
            match ret {
                Ok(mut grab) => {
                    if let Some(keyboard) = seat.get_keyboard() {
                        // Allow the grab for popup to happen for following cases:
                        // 1. keyboard grab is by an IME, or
                        // 2. the serial is from pointer event
                        let pointer_grabbed = seat
                            .get_pointer()
                            .is_some_and(|pointer| pointer.has_grab(serial));
                        let ime_grabbed = seat.input_method().keyboard_grab_client().is_some();
                        if keyboard.is_grabbed()
                            && !(ime_grabbed
                                || pointer_grabbed
                                || keyboard.has_grab(serial)
                                || keyboard.has_grab(grab.previous_serial().unwrap_or(serial)))
                        {
                            grab.ungrab(PopupUngrabStrategy::All);
                            return;
                        }
                        Shell::set_focus(
                            self,
                            grab.current_grab().as_ref(),
                            &seat,
                            Some(serial),
                            false,
                        );
                        keyboard.set_grab(self, PopupKeyboardGrab::new(&grab), serial);
                    }

                    if let Some(pointer) = seat.get_pointer() {
                        if pointer.is_grabbed()
                            && !(pointer.has_grab(serial)
                                || pointer.has_grab(
                                    grab.previous_serial().unwrap_or_else(|| grab.serial()),
                                ))
                        {
                            grab.ungrab(PopupUngrabStrategy::All);
                            return;
                        }
                        pointer.set_grab(self, PopupPointerGrab::new(&grab), serial, Focus::Keep);
                    }

                    seat.user_data()
                        .insert_if_missing(|| PopupGrabData::new(None));
                    seat.user_data()
                        .get::<PopupGrabData>()
                        .unwrap()
                        .set(Some(grab));
                }
                Err(err) => {
                    tracing::warn!("Failed to grab popup: {:?}", err);
                }
            }
        } else {
            tracing::warn!("No root for grab.");
        }
    }

    fn reposition_request(
        &mut self,
        surface: PopupSurface,
        positioner: PositionerState,
        token: u32,
    ) {
        surface.with_pending_state(|state| {
            let geometry = positioner.get_geometry();
            state.geometry = geometry;
            state.positioner = positioner;
        });

        self.common
            .shell
            .read()
            .unconstrain_popup(&PopupKind::from(surface.clone()));
        surface.send_repositioned(token);
    }

    fn move_request(&mut self, surface: ToplevelSurface, seat: WlSeat, serial: Serial) {
        let seat = Seat::from_resource(&seat).unwrap();
        let mut shell = self.common.shell.write();
        if let Some((grab, focus)) = shell.move_request(
            surface.wl_surface(),
            &seat,
            serial,
            ReleaseMode::NoMouseButtons,
            false,
            &self.common.config,
            &self.common.event_loop_handle,
            true,
            ModalBehavior::Block,
        ) {
            std::mem::drop(shell);
            match grab.grab_type() {
                GrabType::Touch => seat.get_touch().unwrap().set_grab(self, grab, serial),
                GrabType::Pointer => seat
                    .get_pointer()
                    .unwrap()
                    .set_grab(self, grab, serial, focus),
                GrabType::TabletTool => seat
                    .tablet_seat()
                    .get_tool(grab.tool().unwrap())
                    .unwrap()
                    .set_grab(self, grab, InputTime::now(), serial, focus),
            }
        }
    }

    fn resize_request(
        &mut self,
        surface: ToplevelSurface,
        seat: WlSeat,
        serial: Serial,
        edges: xdg_toplevel::ResizeEdge,
    ) {
        let seat = Seat::from_resource(&seat).unwrap();
        let mut shell = self.common.shell.write();
        if let Some((grab, focus)) = shell.resize_request(
            surface.wl_surface(),
            &seat,
            serial,
            edges.into(),
            self.common.config.cosmic_conf.edge_snap_threshold,
            true,
            ModalBehavior::Block,
        ) {
            std::mem::drop(shell);
            match grab.grab_type() {
                GrabType::Touch => seat.get_touch().unwrap().set_grab(self, grab, serial),
                GrabType::Pointer => seat
                    .get_pointer()
                    .unwrap()
                    .set_grab(self, grab, serial, focus),
                GrabType::TabletTool => seat
                    .tablet_seat()
                    .get_tool(grab.tool().unwrap())
                    .unwrap()
                    .set_grab(self, grab, InputTime::now(), serial, focus),
            }
        }
    }

    fn minimize_request(&mut self, surface: ToplevelSurface) {
        let mut shell = self.common.shell.write();
        shell.minimize_request(surface.wl_surface(), ModalBehavior::Ignore)
    }

    fn maximize_request(&mut self, surface: ToplevelSurface) {
        let mut shell = self.common.shell.write();
        if let Some(mapped) = shell.element_for_surface(surface.wl_surface()).cloned() {
            let seat = shell.seats.last_active().clone();
            shell.maximize_request(
                &mapped,
                &seat,
                true,
                &self.common.event_loop_handle,
                ModalBehavior::Ignore,
            )
        } else if let Some(pending) = shell
            .pending_windows
            .iter_mut()
            .find(|pending| pending.surface.wl_surface().as_deref() == Some(surface.wl_surface()))
        {
            pending.maximized = true;
        }
    }

    fn unmaximize_request(&mut self, surface: ToplevelSurface) {
        let mut shell = self.common.shell.write();
        if let Some(mapped) = shell.element_for_surface(surface.wl_surface()).cloned() {
            shell.unmaximize_request(&mapped, ModalBehavior::Ignore);
        } else if let Some(pending) = shell
            .pending_windows
            .iter_mut()
            .find(|pending| pending.surface.wl_surface().as_deref() == Some(surface.wl_surface()))
        {
            pending.maximized = false;
        }
    }

    fn fullscreen_request(&mut self, surface: ToplevelSurface, output: Option<WlOutput>) {
        let mut shell = self.common.shell.write();
        let seat = shell.seats.last_active().clone();
        let output = output
            .as_ref()
            .and_then(Output::from_resource)
            .or_else(|| {
                shell
                    .visible_output_for_surface(surface.wl_surface())
                    .cloned()
            })
            .unwrap_or_else(|| seat.focused_or_active_output());

        match shell.fullscreen_request(
            &surface,
            output.clone(),
            &self.common.event_loop_handle,
            ModalBehavior::Ignore,
        ) {
            Some(target) => {
                std::mem::drop(shell);
                Shell::set_focus(self, Some(&target), &seat, None, true);
            }
            None => {
                if let Some(pending) = shell.pending_windows.iter_mut().find(|pending| {
                    pending.surface.wl_surface().as_deref() == Some(surface.wl_surface())
                }) {
                    pending.fullscreen = Some(output);
                }
            }
        }
    }

    fn unfullscreen_request(&mut self, surface: ToplevelSurface) {
        let mut shell = self.common.shell.write();
        let seat = shell.seats.last_active().clone();
        let should_focus = seat
            .get_keyboard()
            .unwrap()
            .current_focus()
            .is_some_and(|target| {
                if let KeyboardFocusTarget::Fullscreen(s) = target {
                    s == surface
                } else {
                    false
                }
            });

        if let Some(target) = shell.unfullscreen_request(
            &surface,
            &self.common.event_loop_handle,
            ModalBehavior::Ignore,
        ) {
            std::mem::drop(shell);
            if should_focus {
                Shell::set_focus(self, Some(&target), &seat, None, true);
            }
        } else if let Some(pending) = shell
            .pending_windows
            .iter_mut()
            .find(|pending| pending.surface.wl_surface().as_deref() == Some(surface.wl_surface()))
        {
            pending.fullscreen.take();
        }
    }

    fn toplevel_destroyed(&mut self, surface: ToplevelSurface) {
        for (popup, _) in smithay::desktop::PopupManager::popups_for_surface(surface.wl_surface()) {
            if let smithay::desktop::PopupKind::Xdg(ref xdg_popup) = popup {
                xdg_popup.send_popup_done();
            }
        }

        let (output, clients) = {
            let mut shell = self.common.shell.write();

            for seat in shell.seats.iter() {
                if let Some(data) = seat.user_data().get::<PopupGrabData>() {
                    let mut should_ungrab = false;
                    let grab = data.take();
                    if let Some(ref grab) = grab {
                        if grab.has_ended() {
                            should_ungrab = true;
                        } else if let Some(target) = grab.current_grab()
                            && let Some(wl_surface) = target.wl_surface()
                            && (wl_surface.as_ref() == surface.wl_surface()
                                || smithay::desktop::PopupManager::popups_for_surface(
                                    surface.wl_surface(),
                                )
                                .any(|(p, _)| p.wl_surface() == wl_surface.as_ref()))
                        {
                            should_ungrab = true;
                        }
                    }
                    if should_ungrab {
                        if let Some(mut grab) = grab {
                            grab.ungrab(PopupUngrabStrategy::All);
                        }
                    } else {
                        data.set(grab);
                    }
                }
            }

            let seat = shell.seats.last_active().clone();

            // Clean up pending_windows for surfaces that were never mapped.
            shell
                .pending_windows
                .retain(|pending| pending.surface != surface);

            let output = shell
                .visible_output_for_surface(surface.wl_surface())
                .cloned();
            let _ = shell.unmap_surface(
                surface.wl_surface(),
                &seat,
                &mut self.common.toplevel_info_state,
            );
            if let Some(output) = output.as_ref() {
                shell.refresh_active_space(output);
            }

            // animations might be unblocked now
            (output, shell.update_animations())
        };

        {
            let dh = self.common.display_handle.clone();
            for client in clients.values() {
                client_compositor_state(client).blocker_cleared(self, &dh);
            }
        }

        if let Some(output) = output.as_ref() {
            self.backend.schedule_render(output);
        }
    }

    fn show_window_menu(
        &mut self,
        surface: ToplevelSurface,
        seat: WlSeat,
        serial: Serial,
        mut location: Point<i32, Logical>,
    ) {
        let seat = Seat::from_resource(&seat).unwrap();
        location -= with_states(surface.wl_surface(), |states| {
            states
                .cached_state
                .get::<SurfaceCachedState>()
                .current()
                .geometry
        })
        .unwrap_or_default()
        .loc;

        let shell = self.common.shell.read();
        let res = shell.menu_request(
            true,
            surface.wl_surface(),
            &seat,
            serial,
            location,
            false,
            &self.common.config,
            &self.common.event_loop_handle,
        );
        if let Some((grab, focus)) = res {
            std::mem::drop(shell);
            seat.get_pointer()
                .unwrap()
                .set_grab(self, grab, serial, focus)
        }
    }
}

impl XdgDialogHandler for State {
    fn dialog_hint_changed(&mut self, _toplevel: ToplevelSurface, _hint: ToplevelDialogHint) {
        Shell::redirect_blocked_focus(self);
    }
}
