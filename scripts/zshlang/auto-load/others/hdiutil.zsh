##
function remap-fn-to-f18-darwin {
  : "usage: remap-fn-to-f18-darwin
Maps fn to F18 (the hyper toggle) and Caps Lock to Escape on every keyboard.
macOS's own Caps Lock setting (Settings: Keyboard > Modifier Keys) is stored per
keyboard model, so a new keyboard starts without it; this covers that gap.
Resets at reboot."
  #: [[id:5fed1cf2-0ca9-44f4-b10a-98658ed4b094][hdiutil]]
  ##
  ecgray "$0"

  #: `--set' replaces the whole map, so both entries must be in it.
  hidutil property --set '{"UserKeyMapping":[
            {
              "HIDKeyboardModifierMappingSrc": 0xFF00000003,
              "HIDKeyboardModifierMappingDst": 0x70000006D
            },
            {
              "HIDKeyboardModifierMappingSrc": 0x700000039,
              "HIDKeyboardModifierMappingDst": 0x700000029
            }
        ]}'
  #: This works for both the internal keyboard and external Magic Keyboards.
}
##
