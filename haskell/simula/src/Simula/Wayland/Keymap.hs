-- | Turns the keys of Godot into the key codes of Linux, which Wayland uses.
module Simula.Wayland.Keymap
  ( evdevKey,
    mappedKeys,
    evdevButton,
  )
where

import Data.Map.Strict qualified as Map
import Data.Word (Word32)
import Godot.Enums.K (Key (..))
import Godot.Enums.M (MouseButton (..))

-- | The Linux code (@KEY_*@ of @linux/input-event-codes.h@) of a physical key
-- of Godot.
evdevKey :: Key -> Maybe Word32
evdevKey key = Map.lookup key keys

-- | The keys which have a Linux code: the keys which a client can be given.
mappedKeys :: [Key]
mappedKeys = Map.keys keys

keys :: Map.Map Key Word32
keys =
  Map.fromList
    [ (KeyA, 30),
      (KeyB, 48),
      (KeyC, 46),
      (KeyD, 32),
      (KeyE, 18),
      (KeyF, 33),
      (KeyG, 34),
      (KeyH, 35),
      (KeyI, 23),
      (KeyJ, 36),
      (KeyK, 37),
      (KeyL, 38),
      (KeyM, 50),
      (KeyN, 49),
      (KeyO, 24),
      (KeyP, 25),
      (KeyQ, 16),
      (KeyR, 19),
      (KeyS, 31),
      (KeyT, 20),
      (KeyU, 22),
      (KeyV, 47),
      (KeyW, 17),
      (KeyX, 45),
      (KeyY, 21),
      (KeyZ, 44),
      (Key0, 11),
      (Key1, 2),
      (Key2, 3),
      (Key3, 4),
      (Key4, 5),
      (Key5, 6),
      (Key6, 7),
      (Key7, 8),
      (Key8, 9),
      (Key9, 10),
      (KeyF1, 59),
      (KeyF2, 60),
      (KeyF3, 61),
      (KeyF4, 62),
      (KeyF5, 63),
      (KeyF6, 64),
      (KeyF7, 65),
      (KeyF8, 66),
      (KeyF9, 67),
      (KeyF10, 68),
      (KeyF11, 87),
      (KeyF12, 88),
      (KeySpace, 57),
      (KeyApostrophe, 40),
      (KeyComma, 51),
      (KeyMinus, 12),
      (KeyPeriod, 52),
      (KeySlash, 53),
      (KeySemicolon, 39),
      (KeyEqual, 13),
      (KeyBracketleft, 26),
      (KeyBackslash, 43),
      (KeyBracketright, 27),
      (KeyQuoteleft, 41),
      -- Godot reports the grave key as @KeySection@ on some systems (Wayland, US
      -- layout), while its keycode is @KeyQuoteleft@
      (KeySection, 41),
      (KeyEscape, 1),
      (KeyTab, 15),
      (KeyBackspace, 14),
      (KeyEnter, 28),
      (KeyKpEnter, 96),
      (KeyInsert, 110),
      (KeyDelete, 111),
      (KeyHome, 102),
      (KeyEnd, 107),
      (KeyLeft, 105),
      (KeyUp, 103),
      (KeyRight, 106),
      (KeyDown, 108),
      (KeyPageup, 104),
      (KeyPagedown, 109),
      (KeyShift, 42),
      (KeyCtrl, 29),
      (KeyMeta, 125),
      (KeyAlt, 56),
      (KeyCapslock, 58)
    ]

-- | The Linux code (@BTN_*@) of a mouse button of Godot: left, right and middle.
evdevButton :: MouseButton -> Maybe Word32
evdevButton MouseButtonLeft = Just 0x110
evdevButton MouseButtonRight = Just 0x111
evdevButton MouseButtonMiddle = Just 0x112
evdevButton _ = Nothing
