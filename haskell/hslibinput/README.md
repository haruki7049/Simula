# hslibinput

Haskell bindings to [libinput](https://wayland.freedesktop.org/libinput/doc/latest/),
for the keyboards of a seat.

A compositor which runs without a host display, on a tty, gets no keys from its
engine. This reads them from the devices of the seat instead. The devices are
opened through [libseat](https://git.sr.ht/~kennylevinsen/seatd), which asks logind
or seatd for them, or opens them itself, so a user who is not in the `input` group
can read them where a session manager gives them out. libinput finds the devices
with udev, and follows the ones which come and go.

Only the keys are bound: the pointers and the other devices are not.

```haskell
import qualified Libinput

main :: IO ()
main = do
  Right input <- Libinput.open Nothing
  -- wait for Libinput.seatFd and Libinput.inputFd to be readable, then:
  _ <- Libinput.dispatch input
  key <- Libinput.nextKey input
  print key
  Libinput.close input
```

`Libinput.open` fails if there is no seat, which is the case in a build sandbox.
