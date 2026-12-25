-- | What is listened to on a thing from the moment it is heard of until it is destroyed, kept by the
-- thing: the hooks of an X11 window, which has no Wayland surface to make a window of until the
-- X server has associated one with it.
module Simula.Wayland.Hooks
  ( Hooks,
    hook,
    unhook,
  )
where

-- | The things, the latest first, and what is listened to on each.
type Hooks key listener = [(key, [listener])]

-- | A thing which is heard of, and what is listened to on it.
hook :: key -> [listener] -> Hooks key listener -> Hooks key listener
hook key listeners = ((key, listeners) :)

-- | A thing which is destroyed: the hooks without it, and what was listened to on it, to be let go of.
unhook :: (Eq key) => key -> Hooks key listener -> (Hooks key listener, [listener])
unhook key hooks = (filter ((/= key) . fst) hooks, concatMap snd (filter ((== key) . fst) hooks))
