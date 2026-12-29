---
title: Bring a view back when its graphics device is lost
status: open
priority: 2
issue-type: task
created-at: "2026-12-30T01:49:52.473518+02:00"
---

Problem: when the browser loses a view's WebGPU device, as on a driver's reset or a restart of its graphics process, src/lib/browser/viewport.js setup says 'WebGPU device lost', the last picture stays frozen, zoom does nothing and only a reload brings the view back; and a mesh whose buffers the card has no memory for is no error of that mesh: every later frame that draws it is an invalid command buffer, a black canvas (both emulated on Maki's view, 30 December 2026: buffers over 60 KB made invalid; device.destroy()). Acceptance: after a lost device the view takes a new one and draws the same picture at the same view, section, highlight and selection with no reload, its meshes asked again only where nothing holds them; a mesh without memory is failed as a mesh that throws is (failed(handle)), the frame draws the rest, and the program is told which. A public word, if one is needed, goes to Joel first. Depends: none. Claim: unassigned.
