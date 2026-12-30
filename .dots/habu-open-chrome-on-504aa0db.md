---
title: "Open Chrome on the machine's own card"
status: open
priority: 2
issue-type: task
created-at: "2026-12-30T07:47:43.099961+02:00"
---

Problem: CHROME (src/lib/browser/chrome.f:275 and 298) always starts Chrome on its software renderer, so a program that checks a view never sees what a person's card draws; on weltbau a stand-in script swaps the switches (--use-angle=vulkan --use-vulkan=native --enable-features=Vulkan,WebGPU --ignore-gpu-blocklist) and Chrome runs headless on the M1's card, the same picture each launch but for shadows (/tmp/tim-van/realcard/gpuchrome.sh; adding VulkanFromANGLE and DefaultANGLEVulkan crashes Chrome's graphics process there). Acceptance: a caller asks for the machine's card and is told, by the adapter's name, which it got; asking on a machine without one is an error of its own, never the software renderer unsaid. The word or field that asks is public: its name goes to Joel first. Depends: none. Claim: unassigned.
