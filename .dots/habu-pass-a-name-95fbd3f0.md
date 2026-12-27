---
title: Pass a name only an unread DTD declares
status: open
priority: 2
issue-type: task
created-at: "2026-12-27T07:33:23.205665+01:00"
---

Problem: a document whose DOCTYPE names a DTD may use entities that DTD declares, such as `&backslash;`; the XML reader passes the DOCTYPE without reading the DTD (src/lib/xml/read.f SKIP-DOCTYPE) and then rejects the reference as E-ENTITY (src/lib/xml/scalar.f NAMED-SCALAR). XML 1.0 section 4.1 makes such a reference no fault of the document for a reader that does not read the DTD. One file of the 1,504 XML files in Tender's store is refused for it. Acceptance: in a document whose DOCTYPE names a DTD, a reference to a name that is not predefined reads as its own letters, `&` and `;` included, in text and in an attribute's value; in any other document it stays E-ENTITY. Depends: none. Claim: unassigned.
