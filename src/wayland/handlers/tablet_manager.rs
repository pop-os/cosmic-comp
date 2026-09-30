// SPDX-License-Identifier: GPL-3.0-only

use crate::{
    shell::{SeatExt, focus::target::PointerFocusTarget},
    state::State,
};
use smithay::{
    input::Seat,
    input::{
        pointer::CursorImageStatus,
        tablet::{TabletSeatHandler, tool::TabletToolHandle},
    },
};

impl TabletSeatHandler for State {
    type ToolFocus = PointerFocusTarget;

    fn tablet_tool_image(
        &mut self,
        seat: &Seat<State>,
        tool: &TabletToolHandle<State>,
        image: CursorImageStatus,
    ) {
        let mut tablet_cursors = seat.tablet_cursors().lock().unwrap();
        if let Some((image_ref, _)) = tablet_cursors.get_mut(tool.descriptor()) {
            *image_ref = image;
        }
    }
}
