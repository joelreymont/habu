---
title: Give each Windows AIO slot its own handle
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T15:55:52.920719+01:00"
---

Problem: src/lib/aio/windows.f Q-DISARM cancels a slot's pending read through the descriptor the caller armed (SLOT-CANCEL, OS-FILE:OVL-CANCEL). If the caller closed that descriptor while a child still holds a duplicate (src/lib/os-process/windows.f DUP-SLOT), CancelIoEx reaches nothing and OVL-CANCEL waits until the child closes its copy. Acceptance: each slot reads through its own duplicate of the handle, which a re-arm keeps only when CompareObjectHandles says it is the same object, so Q-DISARM ends the read at once. A pulsar run that arms a pipe read end, hands a duplicate to a sleeping child, closes its own end and disarms returns within 100 ms. Depends: none. Claim: unassigned.
