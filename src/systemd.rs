// SPDX-License-Identifier: GPL-3.0-only

use crate::state::Common;
use libsystemd::daemon::{NotifyState, booted, notify};
use tracing::{error, warn};

pub fn ready(common: &Common) {
    if booted() {
        let environment = vec![
            format!("WAYLAND_DISPLAY={}", common.socket.to_string_lossy()),
            format!(
                "DISPLAY={}",
                common
                    .xwayland_state
                    .as_ref()
                    .map(|s| format!(":{}", s.display))
                    .unwrap_or_default()
            ),
        ];
        if let Err(err) = zbus::block_on(async {
            common
                .dbus_state
                .session_conn()
                .await?
                .call_method(
                    Some("org.freedesktop.systemd1"),
                    "/org/freedesktop/systemd1",
                    Some("org.freedesktop.systemd1.Manager"),
                    "SetEnvironment",
                    &(environment,),
                )
                .await
        }) {
            warn!(
                ?err,
                "Failed to import WAYLAND_DISPLAY/DISPLAY into systemd"
            );
        }
    }

    if let Err(err) = notify(false, &[NotifyState::Ready]) {
        error!(?err, "Failed to notify systemd");
    }
}
