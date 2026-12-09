# gg issue #33018: create an image in `frame_fn`

From the V repository root on Linux, with `./v` built and the usual `gg` build dependencies:

```sh
bash vlib/gg/testdata/frame_image_33018/verify.sh
```

The runner uses Xvfb with software OpenGL when `xvfb-run` is available, or an existing X11 display
otherwise. It prints the temporary directory containing the probe and both PNG captures.

The left image is loaded before `run()` and serves as the control. The right image is loaded on
frame 1. The probe captures each frame immediately after drawing, before the buffer swap. The
check passes only if the control is visible and the images match in both captures. On affected
builds, the right image is black and the runner exits with status 1.

To check the harness on an affected build, run the same probe with the byte-array workaround:

```sh
bash vlib/gg/testdata/frame_image_33018/verify.sh --memory
```

This should pass even before the fix. It does not replace the default regression check.
