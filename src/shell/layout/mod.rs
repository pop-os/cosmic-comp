// SPDX-License-Identifier: GPL-3.0-only

use cosmic_settings_config::{shortcuts::action::Orientation, window_rules::ApplicationException};
use regex::{Regex, RegexSet};
use smithay::{
    desktop::WindowSurface,
    wayland::{
        compositor::with_states,
        shell::xdg::{XdgToplevelSurfaceData, dialog::ToplevelDialogHint},
    },
    xwayland::xwm::WmWindowType,
};
use tracing::warn;

use super::CosmicSurface;

pub mod floating;
pub mod tiling;

fn minimize_alpha(progress: f32) -> f32 {
    1.0 - ((progress - 0.5).max(0.0) * 2.0)
}

fn unminimize_alpha(progress: f32) -> f32 {
    (progress * 2.0).min(1.0)
}

pub fn is_dialog(window: &CosmicSurface) -> bool {
    // Check "window type"
    match window.0.underlying_surface() {
        WindowSurface::Wayland(toplevel) => {
            if with_states(toplevel.wl_surface(), |states| {
                let attrs = states
                    .data_map
                    .get::<XdgToplevelSurfaceData>()
                    .unwrap()
                    .lock()
                    .unwrap();
                attrs.parent.is_some() || attrs.dialog_hint == ToplevelDialogHint::Modal
            }) {
                return true;
            }
        }
        WindowSurface::X11(surface) => {
            if surface.is_override_redirect()
                || surface.is_modal()
                || !matches!(
                    surface.window_type(),
                    None | Some(WmWindowType::Normal) | Some(WmWindowType::Utility)
                )
            {
                return true;
            }
        }
    };

    // Check if sizing suggest dialog
    let max_size = window.max_size_without_ssd();
    let min_size = window.min_size_without_ssd();

    min_size.is_some() && min_size == max_size
}

#[derive(Debug, Clone, Default)]
pub struct TilingExceptions {
    app_ids: RegexSet,
    titles: RegexSet,
}

impl TilingExceptions {
    pub fn new<'a, I>(exceptions_config: I) -> Self
    where
        I: Iterator<Item = &'a ApplicationException>,
    {
        let mut app_ids = Vec::new();
        let mut titles = Vec::new();

        for exception in exceptions_config {
            if let Err(e) = Regex::new(&exception.appid) {
                warn!("Invalid regex for appid: {}, {}", exception.appid, e);
                continue;
            }
            if let Err(e) = Regex::new(&exception.title) {
                warn!("Invalid regex for title: {}, {}", exception.appid, e);
                continue;
            }

            app_ids.push(exception.appid.clone());
            titles.push(exception.title.clone());
        }

        Self {
            app_ids: RegexSet::new(app_ids).unwrap(),
            titles: RegexSet::new(titles).unwrap(),
        }
    }
}

pub fn has_floating_exception(exceptions: &TilingExceptions, window: &CosmicSurface) -> bool {
    // else take a look at our exceptions
    let appid_matches = exceptions.app_ids.matches(&window.app_id());
    let title_matches = exceptions.titles.matches(&window.title());
    for idx in appid_matches.into_iter() {
        if title_matches.matched(idx) {
            return true;
        }
    }

    false
}

#[derive(Debug, Clone)]
struct WorkspaceAssignment {
    app_id: Regex,
    title: Regex,
    workspace_name: String,
}

#[derive(Debug, Clone, Default)]
pub struct WorkspaceAssignments {
    assignments: Vec<WorkspaceAssignment>,
}

impl WorkspaceAssignments {
    pub fn new<'a, I>(assignments_config: I) -> Self
    where
        I: Iterator<Item = &'a cosmic_settings_config::window_rules::WorkspaceAssignment>,
    {
        let assignments = assignments_config
            .filter(|assignment| assignment.enabled)
            .filter_map(|assignment| {
                let app_id = match Regex::new(&assignment.appid) {
                    Ok(r) => r,
                    Err(e) => {
                        warn!("Invalid regex for appid: {}, {}", assignment.appid, e);
                        return None;
                    }
                };

                let title = match Regex::new(&assignment.title) {
                    Ok(r) => r,
                    Err(e) => {
                        warn!("Invalid regex for title: {}, {}", assignment.title, e);
                        return None;
                    }
                };

                Some(WorkspaceAssignment {
                    app_id,
                    title,
                    workspace_name: assignment.workspace_name.clone(),
                })
            })
            .collect();

        Self { assignments }
    }
}

pub fn get_workspace_assignment(
    assignments: &WorkspaceAssignments,
    window: &CosmicSurface,
) -> Option<String> {
    let app_id = window.app_id();
    let title = window.title();

    assignments
        .assignments
        .iter()
        .find(|a| a.app_id.is_match(&app_id) && a.title.is_match(&title))
        .map(|a| a.workspace_name.clone())
}
