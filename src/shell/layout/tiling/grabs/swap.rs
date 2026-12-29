use cosmic_settings_config::shortcuts;
use smithay::{
    backend::input::{InputTime, KeyState, Keycode},
    input::{
        Seat, SeatHandler,
        keyboard::{
            GrabStartData as KeyboardGrabStartData, KeyboardGrab, KeyboardInnerHandle,
            KeysymHandle, ModifiersState,
        },
    },
    utils::Serial,
};

use crate::{
    config::key_bindings::cosmic_modifiers_from_smithay,
    input::InputBackendId,
    shell::{Trigger, layout::tiling::NodeDesc},
    state::State,
};

pub struct SwapWindowGrab {
    seat: Seat<State>,
    desc: NodeDesc,
}

impl SwapWindowGrab {
    pub fn new(seat: Seat<State>, desc: NodeDesc) -> Self {
        SwapWindowGrab { seat, desc }
    }
}

impl KeyboardGrab<State> for SwapWindowGrab {
    fn input(
        &mut self,
        data: &mut State,
        handle: &mut KeyboardInnerHandle<'_, State>,
        keycode: Keycode,
        state: KeyState,
        modifiers: Option<ModifiersState>,
        serial: Serial,
        time: InputTime,
    ) {
        if !matches!(&data.common.shell.read().overview_mode.active_trigger(), Some(Trigger::KeyboardSwap(_, d)) if d == &self.desc)
        {
            handle.unset_grab(self, data, serial, false);
            return;
        }

        if state == KeyState::Released {
            return;
        }

        let xkb = handle.xkb();
        let syms = KeysymHandle::new(&xkb, keycode).raw_syms();
        let focus_bindings = &data
            .common
            .config
            .shortcuts
            .iter()
            .filter(|(_, action)| matches!(action, shortcuts::Action::Focus(_)))
            .map(|(pattern, action)| {
                let shortcuts::Action::Focus(direction) = action else {
                    unreachable!()
                };
                (pattern.key, *direction)
            })
            .collect::<Vec<_>>();
        let Some(direction) = syms.iter().find_map(|sym| {
            focus_bindings.iter().find_map(|(key, direction)| {
                (key.is_some() && sym == key.as_ref().unwrap()).then_some(*direction)
            })
        }) else {
            return;
        };

        data.handle_shortcut_action(
            shortcuts::Action::Focus(direction),
            &InputBackendId::Normal,
            &self.seat,
            serial,
            time,
            shortcuts::Binding {
                modifiers: modifiers
                    .map(cosmic_modifiers_from_smithay)
                    .unwrap_or_default(),
                keycode: None,
                key: Some(KeysymHandle::new(&xkb, keycode).modified_sym()),
                description: None,
            },
            None,
            crate::input::actions::Origin::Keyboard,
            true,
        );
    }

    fn input_repeat(
        &mut self,
        _data: &mut State,
        _handle: &mut KeyboardInnerHandle<'_, State>,
        _keycode: Keycode,
        _serial: Serial,
        _time: InputTime,
    ) {
    }

    fn set_focus(
        &mut self,
        data: &mut State,
        handle: &mut KeyboardInnerHandle<'_, State>,
        focus: Option<<State as SeatHandler>::KeyboardFocus>,
        serial: Serial,
    ) {
        handle.set_focus(data, focus, serial)
    }

    fn start_data(&self) -> &KeyboardGrabStartData<State> {
        &KeyboardGrabStartData { focus: None }
    }

    fn unset(&mut self, _state: &mut State) {}
}
