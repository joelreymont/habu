\ model.f - package MODEL, a Habu library: a client for model providers over
\ CURL. Chat speaks OpenAI's Responses protocol; embeddings go to an
\ OpenAI-shaped provider or Ollama's native route. A chat call answers a
\ schema with one JSON object (CONTENT$), with WEB-SEARCH! after the
\ provider's web searches (SEARCHES, SOURCES), or offers tools and answers one
\ tool call or, with TOOL-OPTIONAL!, one or a message (OUTPUT$); COUNT-INPUT
\ counts a chat request's input tokens without generating, and COMPACT
\ replaces its input with the provider's compacted window; with COMPACT-AT!
\ the provider compacts a chat's input inside its request, a compaction item
\ opening the reply's output. The client's API key is read from the native
\ credential store through SECRET, with a caller's journal and recorder.
\ Each failure the provider, the transport or the key's store caused is logged
\ through LOG (tag `model`) with the caller's LOG-NOTE!, never the request body
\ nor, above debug, the reply's text. After MODEL:LOG each send that went out
\ writes one info line as it lands.
\ Test: src/lib/net/model-test.f.
\ STORAGE CLASS. CALLER-OWNED: each call and settings record, and the arena
\ OPEN allocates for a call until CLOSE. PROCESS-WIDE: the instructions,
\ schemas, tools and parts open calls hold, each once however many hold it and
\ freed with its last holder, under one lock (SHARED-LOCK); the list of
\ rate-limit windows chat and embedding replies report, never freed, under one
\ lock (WINDOW-LOCK), and MODEL:LOG's flag, written before the first call.
require src/lib/base64.f
require src/lib/byte-buffer.f
require src/lib/entropy.f
require src/lib/f64-text.f
require src/lib/error.f
require src/lib/float32.f
require src/lib/float32-buffer.f
require src/lib/fmt.f
require src/lib/fs.f
require src/lib/fsm.f
require src/lib/heap.f
require src/lib/json.f
require src/lib/le.f
require src/lib/log.f
require src/lib/map-core.f
require src/lib/map.f
require src/lib/memory.f
require src/lib/net/curl.f
require src/lib/net/event-stream.f
require src/lib/os-memory.f
require src/lib/reason.f
require src/lib/secret.f
require src/lib/span.f
require src/lib/string.f
require src/lib/string-option.f
require src/lib/task.f
require src/lib/time.f
require src/lib/vector.f
require src/lib/json/write.f
require src/lib/json/read.f
require src/lib/json/value.f
require src/lib/adt/result.f

\ One exclusive call context per worker. Results borrow its arena until the
\ next CHAT, START, COUNT-INPUT, COMPACT, EMBED, START-EMBED, REPLAY or CLOSE.
\ CANCEL, REQUEST-STOP and REQUEST-LAST may run concurrently with a call.
\ Generation and embedding are each configured explicitly, with no implicit
\ model or fallback.
\ The caller starts Habu's AIO and CURL loops before HTTP calls and keeps model
\ work outside PostgreSQL transactions. No API key reaches a request body,
\ response, error, log line or producer record: a key is read only into the
\ HTTP header line, which is wiped once libcurl copies it or a resting call or
\ KEY-REFUSED? has looked at it, and of it the call keeps only its SHA-256.
\ A caller that looks its journal up itself, such as on another task, finishes
\ the request with JOURNAL-INPUT$, looks that input up, then sends the request
\ with CHAT or restores the saved record with REPLAY. COUNT-INPUT counts a
\ built request and leaves it built for the CHAT or START that sends it;
\ COMPACT leaves the compacted window built in its place. A chat, count,
\ compaction or embed that faults keeps its request: PURPOSE! and the same word
\ send it again, its body and journal input built from the settings then in
\ force, so the first try's when none changed. A chat that succeeds uses its
\ request up. A task drives many calls by STARTing each,
\ SERVEing each until it answers true, then AWAITing it. A SERVE that answers
\ false leaves no answered read behind it, a call it sent again included: the
\ call rests, or waits on a read whose answer the CURL loop hints. The task
\ TASK:WAITs only straight after a round in which every SERVE answered false,
\ and parks no longer than the earliest RESEND-DUE of its resting and held
\ calls. A wait inside START, START-EMBED or SERVE, in a journal lookup, a
\ recorder, a journal put or CURL's ABANDON, may take the CURL loop's hint
\ for another call, and so may the read of a key a resting call looks at. So
\ START, START-EMBED, and a SERVE that answers false after sending its call
\ again, resting it or looking at its key, post the task's park: its next
\ TASK:WAIT returns at once.
\ On the main thread of a program that answers stops (PROCESS:STOP-FD), the
\ task calls CURL:STOP-ASK before each TASK:WAIT: a SERVE hears a stop only
\ in a take whose read is ready, so a round of resting calls would leave it
\ unanswered until a rest falls due.
\ With TIER-RESEND!, a call whose send fails
\ E-TIER is sent again inside SERVE or AWAIT, naming no tier, and SERVE
\ answers false until that send lands; the tier a call's send names depends
\ on its own sends alone, never on another call's. With
\ RESEND-WAIT!, a send that fails in RESENDS?'s class, once its request left
\ or in its key read at dispatch, has its line written, is recorded when it
\ was dispatched or an earlier send of the call was recorded, and the call
\ rests, started, as long as the provider's
\ Retry-After asked and a random time after it, whose bound doubles with each
\ resend; SERVE answers false until RESEND-DUE, then it or AWAIT sends the
\ same request again: journal input, purpose, model and cache key as last
\ sent, its body and tier too. While the store holds the last key the
\ provider refused the call as unknown, nothing is sent: at each RESEND-DUE
\ the call looks at the store's item and rests on, with no request, record or
\ line.
\ With PACE!, a chat or embedding send that the rate-limit
\ window its provider reported has no room for is held, started with no
\ transfer: SERVE answers false and senses the window again, until it has
\ room, and AWAIT parks until RESEND-DUE; a CANCEL, REQUEST-STOP or
\ REQUEST-LAST lands it E-CANCELLED. A resting or held call's starter is
\ woken, so its SERVE or AWAIT lands it at once. A CANCEL that keeps a
\ landed send from being sent again, by a rest or by TIER-RESEND!, lands
\ the call E-CANCELLED, with a cancelled record when the call records its
\ last send (RECORDS?), at its next SERVE or AWAIT step, which does not
\ park, and answers true. A CANCEL
\ of a landed send that would not be sent again leaves its outcome and
\ answers whether it is E-CANCELLED. REQUEST-STOP does the same and stops
\ the call: no send of it begins again while it is open. REQUEST-LAST is a
\ stop that cuts no transfer: no request of the call leaves after it, and
\ one already out lands with its outcome, or E-CANCELLED where it would rest
\ or go again at the standard tier.
\ SERVE and AWAIT of a started call run on the task that started it. A halt
\ pending at their take of an answer whose transfer has ended is served once
\ they have taken it: the call lands as it would unhalted, then its recorder
\ and put run, a halt point in either serving the halt as below. A halt
\ pending at their take while the transfer runs gives the transfer up, a
\ ready chunk included, and lands the call first, cut as a CANCEL cuts it:
\ E-CANCELLED unless its reply was spoiled or had ended first, which keeps
\ that outcome; one at a SERVE with nothing to take leaves it started; one
\ served during a rest leaves it resting, and one served where a send that
\ ended E-TIER is to be sent again lands the call with that send's outcome.
\ A task that may be halted CANCELs, then AWAITs, each call still started in
\ a finally, catching each AWAIT's fault: a call left started keeps its
\ transfer and its window charge until its task ends.

\ A journal's and a recorder's callbacks each get the caller's ctx unchanged.
\ get appends one record to MODEL's vector, empty, on a hit, which restores
\ the record's content, vectors and producing configuration without a
\ provider call; put commits a newly accepted record before returning. After
\ each request dispatched to a backend, served or failed, and each later send
\ of a recorded call that ends before its request leaves, record gets the
\ call's JSON record and returns its call id; reject gets the id of a call whose
\ reply the library rejected, and that chat's request from JOURNAL-INPUT$. A
\ record that saves the reply in the transaction that books it gets put's text
\ from REPLY-RECORD, and put does not run. A journal replay sends nothing and
\ records nothing. Neither get nor put runs with a transfer out. put and record
\ run with the call landed, reject inside REJECTED; none of the three may CLOSE
\ it. A get, put or reject failure propagates, as does a record failure from a
\ call that otherwise succeeded; RECORD-FAULT keeps record's either way, and
\ RECORD-FAULT$ its text. A halt of the starter pending while put or record
\ runs, one that came during the transfer included, ends it at its first
\ TASK:PAUSE, the call landed E-CANCELLED and still owing it: the call's next
\ AWAIT or CLOSE runs the cut record or put again first, with halts deferred,
\ on the task that calls it, which need not be the starter once the starter no
\ longer uses the call; a put cut after record returned runs alone. record or
\ put may so run twice for one send, its first run perhaps having written
\ before the halt, and each takes a record sent again once. CLOSE frees the
\ call, then throws a failure of the record or put it ran.

package MODEL

private
EXPORT CURL:BORROW-PARTS!
EXPORT CURL:TEXTS-LEN
-9700 constant E-FIRST
-9799 constant E-LAST
\ idle; prepared: JOURNAL-INPUT$ finished the chat request; started: START,
\ START-EMBED, COUNT-INPUT or COMPACT began it; landed: ended, not yet
\ awaited. Busy: started or landed.
ENUM call-state idle prepared started landed ;ENUM
ENUM call-kind chat embed tally compaction ;ENUM
\ What the last awaited call left for CONTENT$ or VECTOR@.
ENUM call-result none content vectors ;ENUM
\ How SERVE and AWAIT resume a transfer: reading feeds each chunk, dropping
\ discards them to its end, heading reads a chat's or an embedding's reply
\ head, then reads on.
ENUM receive-rest reading dropping heading ;ENUM
\ A call's chat input: none, building (PARTS-RESET started it, every write
\ done), broken (a write did not complete) or finished (FINISH-INPUT closed it;
\ a count keeps it finished for the CHAT or START that sends it, and a
\ compaction replaces its parts and items with the window and keeps it
\ finished).
ENUM input-state none building broken finished ;ENUM
\ What a call's reply answers: nothing set yet, its schema, its schema after
\ the provider's web searches (WEB-SEARCH!), a call to one of its tools, or
\ such a call or a message (TOOL-OPTIONAL!).
ENUM reply-form none schema search tools offered ;ENUM
public
\ HTTP-STATUS keeps the status of a 404, 401 or 403. E-CONFIG's REASON:TEXT$
\ is `expected <e>, found <f>; <fix>`, or `<argument> L:C: …` for JSON.
-9700 s" a setter, builder or key spec was given an invalid argument, or the provider answered 404, or 403 with the error code model_not_found, for an unknown model"
   ERROR:CODE E-CONFIG
-9701 s" the provider rejected the key, with 401 or 403 or the error code invalid_api_key in a response, or the key item is missing, empty or not printable: a person must act, and with RESEND-WAIT! a call whose key was rejected waits until then and goes on: one refused as invalid_api_key, or with a 401 that names no code, is not sent again until the store holds another key"
   ERROR:CODE E-KEY
-9702 s" the provider rejected the request for its size, or an OpenAI embed call held more than INPUT-MAX inputs"
   ERROR:CODE E-CAPACITY
-9703 s" the transfer failed, or ran past its time limit before its request was sent whole, or its stream ended before the response did, and the provider may still finish and bill the response"
   ERROR:CODE E-TRANSPORT
-9704 s" the provider answered a status other than 200, or a failed response's named error code, that no other MODEL code names"
   ERROR:CODE E-HTTP
-9705 s" the provider's response, or a journal record replayed for it, is malformed or inconsistent"
   ERROR:CODE E-RESPONSE
-9706 s" the chat response's answer message carries a refusal" ERROR:CODE E-REFUSED
-9707 s" the response ended incomplete: INCOMPLETE-REASON$ names why" ERROR:CODE E-INCOMPLETE
-9709 s" CANCEL ended the call, REQUEST-STOP came before or during it, REQUEST-LAST came before its request left or a resend, or a halt cut its transfer, recorder or journal put"
   ERROR:CODE E-CANCELLED
-9710 s" a MODEL word ran out of turn: a busy or unopened call, a part or item outside building, SERVE or AWAIT unstarted or on another task, VECTOR@ or CONTENT$ without its result"
   ERROR:FAULT E-STATE
-9711 s" the provider is unavailable for now, with status 408, 429 or 5xx, a failed response's error code rate_limit_exceeded, slow_down, server_error or server_is_overloaded, or a failed response or error event naming no code: send the call again later"
   ERROR:CODE E-UNAVAILABLE
-9712 s" the provider cannot serve the request at the service tier it names for now (error code flex_unavailable) and generated nothing: TIER-RESEND! sends such a call again"
   ERROR:CODE E-TIER
-9713 s" the request was sent whole and its reply did not end within the send's time limit: the provider may still finish and bill the response, and the call is not sent again"
   ERROR:CODE E-TIMEOUT
-9714 s" the provider's quota for the key is spent: its error, in a rejected reply or a response, has the type insufficient_quota or a code for an inactive account, no credits or a spend or usage limit reached; a person must restore the account credits or limit; this call ends immediately, and the account admits only a due recovery probe"
   ERROR:CODE E-QUOTA
\ OpenAI's limits: https://platform.openai.com/docs/api-reference/embeddings
\ MODEL counts no embed input's tokens and checks INPUT-MAX only on an OpenAI
\ call; an Ollama call takes any number of inputs.
\ The most inputs one OpenAI EMBED call takes.
2048 constant INPUT-MAX
\ The most tokens one EMBED call's inputs may sum to.
300000 constant TOKENS-PER-EMBED-MAX
\ The most tokens one input may hold.
8192 constant TOKENS-PER-INPUT-MAX

STRUCTURE allocation DERIVE addr
   FIELD base nullable<u8>
   FIELD size n
;STRUCTURE

STRUCTURE call DERIVE addr
   FIELD arena allocation
   FIELD body-w JSON:writer
   FIELD gate TASK:sem
   FIELD gate-ready bool
   FIELD handle option<CURL:handle>
   FIELD transport option<CURL:handle>
   FIELD state call-state
   FIELD cancelled bool
   FIELD stopped bool
   FIELD key-split n
   FIELD dims n
   FIELD deadline n
   FIELD input-tokens n
   FIELD cached-tokens n
   FIELD output-tokens n
   FIELD reasoning-tokens n
   FIELD counted n
   FIELD response-u n
   FIELD content-u n
   FIELD input-count n
   FIELD input-u n
   FIELD vector-at n
   FIELD result call-result
   FIELD parts-count n
   FIELD chat-input input-state
   FIELD form reply-form
   FIELD content-seen bool
   FIELD kind call-kind
   FIELD receive receive-rest
   FIELD component-count n
   FIELD data-count n
   FIELD http-status n
   FIELD incomplete-u n
   FIELD embedding-kind n
   FIELD journal-context n
   FIELD journal-get [ n str ^VEC:vector<u8> -- bool ]
   FIELD journal-put [ n str str -- ]
   FIELD journal-ready bool
   FIELD tier-resend bool
   FIELD pace bool
   FIELD system-cached bool
   FIELD resend-wait n
   FIELD replay-kind option<call-kind>
   FIELD starter n
;STRUCTURE

private

\ The last reply's usage: whether it carried a usage object, and each count,
\ none when the reply omits it or gives null; on a WEB-SEARCH! call, the web
\ search calls its output holds, none when it holds no output. It lives in the
\ call's arena, keeping the by-value call record within the native width
\ ceiling.
STRUCTURE tokens DERIVE addr
   FIELD seen bool
   FIELD input option<n>
   FIELD cached option<n>
   FIELD written option<n>
   FIELD written-30m option<n>
   FIELD written-12h option<n>
   FIELD output option<n>
   FIELD reasoning option<n>
   FIELD searches option<n>
;STRUCTURE

CAST: >TOKENS ( ^u8 -- ^tokens )

\ The installed recorder and the current call's accounting: the purpose
\ PURPOSE! left pending, the label of the call in progress, whether its current
\ send reached the backend, the TIME:MONO-NS a resend began at or, once
\ dispatched, the send left at, the same instant in ms since the epoch, when
\ its transfer ended, its recorded call id, whether its recorder has run for
\ the call, thrown or not, whether its last run took the send's journal
\ record (REPLY-RECORD), the recorder's fault, the libcurl code of the call's
\ failed step, 0 when none, whether the provider throttled the send:
\ HTTP 429, or an error coded rate_limit_exceeded or slow_down, the ms the
\ send was held for its window before it was dispatched, 0 when it was not
\ held, whether WARM! left the next call a warm and whether the call in
\ progress is one, whether the call still holds the last chat's request as it
\ was sent or replayed, and whether REJECTED runs the recorder's reject on it.
STRUCTURE ledger DERIVE addr
   FIELD context n
   FIELD record [ n str -- n ]
   FIELD reject [ n n -- ]
   FIELD ready bool
   FIELD pending-u n
   FIELD label-u n
   FIELD dispatched bool
   FIELD started-ns n
   FIELD started-at n
   FIELD ended-ns n
   FIELD call-id n
   FIELD recorded bool
   FIELD taken bool
   FIELD fault n
   FIELD code n
   FIELD cancelled bool
   FIELD transport n
   FIELD throttled bool
   FIELD held-ms n
   FIELD warm-pending bool
   FIELD warm bool
   FIELD request-held bool
   FIELD judging bool
;STRUCTURE

CAST: >LEDGER ( ^u8 -- ^ledger )

\ A chat's event stream: whether it delivered an event, whether the response
\ ended, an error event's fault, its last event's type entry, its first
\ output's TIME:MONO-NS, 0 if none, the decoder reading it and its state.
STRUCTURE stream DERIVE addr
   FIELD heard bool
   FIELD done bool
   FIELD fault n
   FIELD last n
   FIELD output-ns n
   FIELD decoder option<SSE:decoder>
   FIELD sse SSE:state
;STRUCTURE

CAST: >STREAM ( ^u8 -- ^stream )

\ What the last reply names of what served it: its tier and model, each empty
\ for none, and its created_at, whole seconds since the epoch, none when the
\ reply omits it or gives null.
STRUCTURE served-by DERIVE addr
   FIELD tier ^VEC:vector<u8>
   FIELD model ^VEC:vector<u8>
   FIELD created option<n>
;STRUCTURE

CAST: >SERVED-BY ( ^u8 -- ^served-by )

\ The land machine's steps: settling ends the call's transfer and lands it;
\ recording, serving and rejecting run the recorder; putting puts a served
\ reply, putting-rejection a rejection.
ENUM land-step
   settling recording serving rejecting putting putting-rejection landed
;ENUM
\ How a run ended: cut by a CANCEL, alone or after an unsent or a sent
\ send's failure; or replayed, replay-failed, served, unsent, rejected or
\ failed.
ENUM ending
   cut cut-unsent cut-failed
   replayed replay-failed served unsent rejected failed
;ENUM
\ The tier machine's states: preferred sends the call's tier; resuming begins
\ the call again after a send that ended E-TIER; standard sends none; done
\ sends no more. A landed send is settled, to be sent again (tier-out), or
\ halted, a halt of its starter served there.
ENUM tier-step preferred resuming standard done ;ENUM
ENUM tier-event settled tier-out halted ;ENUM
\ The resend machine's states: sending, a send is out, has landed or is held;
\ begun, a rest just begun, sensed once more in the step that began it;
\ resting, a send RESENDS? accepts waits its rest out; resuming, a due rest's
\ resend begins; held, a paced send waits for its window; done sends no more.
\ A landed send is settled, outside the work or stopped, and a send that
\ never went out held; a rest is early, due or stopped, early too while the
\ store holds the last key the provider refused the call; a held send's
\ window is short or clear, or it is stopped. A landed call's next send is
\ begun, rejected by a stop or CANCEL, or faulted.
ENUM resend-step sending begun resting resuming held done ;ENUM
ENUM sent-event settled outside stopped held ;ENUM
ENUM rest-event early due stopped ;ENUM
ENUM hold-event short clear stopped ;ENUM
ENUM begin-event begun rejected faulted ;ENUM
\ The send machine's states; out, its transfer armed; held, waiting for its
\ window with no transfer; ended, landed.
ENUM send-step looking building pacing sending out held ended ;ENUM
\ How the send's key failed: none when it did not; the item missing, empty
\ or not printable (E-KEY); the store's access denied (SECRET:E-ACCESS), the
\ store not answering for now (SECRET:E-UNAVAILABLE), or no store set up or
\ the service or account invalid (SECRET:E-CONFIG); or the provider refused
\ the key (E-KEY): wrong when it does not know the key, so only another one
\ mends it, else rejected, which a person may mend at the provider.
ENUM key-fault DERIVE eq
   none missing empty unprintable denied unavailable config rejected wrong
;ENUM

\ A meter's last report: limit and left at TIME:MONO-NS told, gain per span ms
\ from the last short one; out, the charges of paced sends whose head is unread.
STRUCTURE meter DERIVE addr
   FIELD seen bool
   FIELD limit n
   FIELD left n
   FIELD told n
   FIELD gain n
   FIELD span n
   FIELD out n
;STRUCTURE

\ A provider's window, made at its key's first report or throttle: until,
\ the TIME:MONO-NS a throttled reply asked no send before.
STRUCTURE window DERIVE addr
   FIELD next nullable<window>
   BUFFER key 32
   FIELD requests meter
   FIELD tokens meter
   FIELD project meter
   FIELD until n
   FIELD quota-strikes n
   FIELD quota-probe bool
;STRUCTURE

\ A paced send's charge: the window it was added to, none while none is
\ out, the next on its task's CHARGES, and what its three meters took into out.
STRUCTURE charge DERIVE addr
   FIELD window nullable<window>
   FIELD next nullable<charge>
   FIELD requests n
   FIELD tokens n
   FIELD project n
;STRUCTURE

\ END-TRANSFER's status, code, spoiling fault and cut; outcome, the fault it
\ throws; step, the land machine's next; tier, the tier machine's; sent, the
\ tier step the last send went out at; resend, the resend machine's state;
\ send, the send machine's last; due, the TIME:MONO-NS a resting call is sent
\ again or looks at its key, or a held send senses its window again, 0 when it
\ is neither; held, the TIME:MONO-NS the send was held at; charge, the send's
\ on its window; resends, how many rests this start has begun; rested, the ms
\ they sum to; looks, how often the current rest has looked at the key and
\ gone on; begun, the call's sends, rests and looks at the key begun since
\ START; retry-after, the seconds the last send's reply asked to wait, in its
\ header or its error object, 0 for none or no reply; report, the fault of a
\ failed send whose line is still to be written, 0 when none; outer, the
\ LANDING ACCOUNT replaced; key-read, how the send's key failed, in its read
\ or at the provider; key-digest, the SHA-256 of the key last read, for a send
\ or by KEY-REFUSED?; refused, whether the provider refused a key of this start
\ as wrong, and refused-digest, the last such key's; look-fault, the code the
\ last look's read threw, which the send it leads to throws instead of reading
\ the key, 0 for none; ending, the land
\ machine's ending, none until the call lands and again once a resend's begin
\ faults; connection, connects, sent-bytes, uploaded, response-status,
\ version, received, first-byte, os-errno and cause, CURL's CONNECTION-ID,
\ CONNECTS, SENT, UPLOADED, RESPONSE-STATUS, HTTP-VERSION, RECEIVED,
\ FIRST-BYTE-US, OS-ERRNO and CAUSE$ of the last transfer that ended,
\ connection below 0 and cause empty while none has.
STRUCTURE receipt DERIVE addr
   FIELD status CURL:http-status
   FIELD code n
   FIELD fault n
   FIELD cut bool
   FIELD replayed bool
   FIELD outcome n
   FIELD step land-step
   FIELD tier tier-step
   FIELD sent tier-step
   FIELD resend resend-step
   FIELD send send-step
   FIELD due n
   FIELD held n
   FIELD charge charge
   FIELD quota-window nullable<window>
   FIELD quota-next nullable<receipt>
   FIELD quota-first bool
   FIELD quota-cleared bool
   FIELD quota-waiting bool          \ idle quota waiter registered under the gate
   BUFFER quota-key 32
   FIELD resends n
   FIELD rested n
   FIELD looks n
   FIELD alerted bool
   FIELD begun n
   FIELD retry-after n
   FIELD report n
   FIELD outer n
   FIELD key-read key-fault
   BUFFER key-digest 32
   FIELD refused bool
   BUFFER refused-digest 32
   FIELD look-fault n
   FIELD ending option<ending>
   FIELD connection n
   FIELD connects n
   FIELD sent-bytes n
   FIELD uploaded n
   FIELD response-status n
   FIELD version n
   FIELD received n
   FIELD first-byte n
   FIELD os-errno n
   FIELD cause ^VEC:vector<u8>
;STRUCTURE

CAST: >RECEIPT ( ^u8 -- ^receipt )

48 constant SHARED-KEY-BYTES

\ A text open calls hold: key, SHARED-KEY$'s; uses, how many holders; kept,
\ the text itself, quoted as a JSON string or as given, as its key says.
STRUCTURE shared DERIVE addr
   BUFFER key SHARED-KEY-BYTES
   FIELD uses n
   FIELD kept ^VEC:vector<u8>
;STRUCTURE

\ plain and cached: a text, cached with the prompt cache's breakpoint.
ENUM part-kind plain cached image ;ENUM

\ An input part: text, the quoted text or the image's bytes; mime, an image's
\ media type, and noted, its object in the journal input, none for a text.
STRUCTURE part DERIVE addr
   FIELD kind part-kind
   FIELD text nullable<shared>
   FIELD mime nullable<shared>
   FIELD noted nullable<shared>
;STRUCTURE

\ A text the draft's JSON leaves out: it belongs before the draft's byte off,
\ as its base64 when coded.
STRUCTURE splice DERIVE addr
   FIELD off n
   FIELD text str
   FIELD coded bool
;STRUCTURE

\ A call's request; journal has no base while there is no journal input.
STRUCTURE request DERIVE addr
   FIELD system nullable<shared>   \ quoted
   FIELD form nullable<shared>     \ the schema or the tools, as the call's form names
   FIELD parts ^VEC:vector<part>
   FIELD splices ^VEC:vector<splice>
   FIELD pieces ^VEC:vector<str>   \ the draft and its splices in order, CURL's body
   FIELD coded ^VEC:vector<bool>   \ which pieces are sent as base64
   FIELD body-u n                  \ the bytes sent of the body last built
   FIELD journal allocation
;STRUCTURE

CAST: >REQUEST ( ^u8 -- ^request )

256 constant SCRATCH-INITIAL
1000 constant US-PER-MS
\ The first rest's bound, doubled with each resend; 33 doublings of it in ns
\ are the most a cell holds.
1000 constant FIRST-REST-MS
33 constant DOUBLINGS-MAX
\ The longest wait a Retry-After is given.
900 constant RETRY-SECONDS-MAX
\ A chat, count or compaction send past this ends curl 28, E-TIMEOUT once its
\ request was sent whole; the longest measured took 11 minutes. Silence ends
\ none, as a model may reason.
1800 constant SEND-SECONDS
\ A chat, count or compaction connect (DNS, TCP, TLS) past this ends E-TRANSPORT.
60 constant CONNECT-SECONDS
\ The room a read of an event stream lands in, and once one fills it
\ (FIT-CHUNK); an event may span reads.
4096 constant CHUNK-BYTES
16384 constant CHUNK-MOST
1 constant OPENAI
2 constant OLLAMA

0 constant SCRATCH-BASE-AT
SCRATCH-BASE-AT 1 cells + constant GEN-HDR-AT
GEN-HDR-AT BUF:HDR-BYTES + constant EMBED-HDR-AT
EMBED-HDR-AT BUF:HDR-BYTES + constant KEY-SPEC-HDR-AT
KEY-SPEC-HDR-AT BUF:HDR-BYTES + constant ITEMS-HDR-AT
ITEMS-HDR-AT BUF:HDR-BYTES + constant DRAFT-AT
DRAFT-AT 1 cells + constant MESSAGE-AT
MESSAGE-AT REQUEST-BYTES + constant INPUT-HDR-AT
INPUT-HDR-AT BUF:HDR-BYTES + constant EFFORT-HDR-AT
EFFORT-HDR-AT BUF:HDR-BYTES + constant TIER-HDR-AT
TIER-HDR-AT BUF:HDR-BYTES + constant ENDPOINT-HDR-AT
ENDPOINT-HDR-AT BUF:HDR-BYTES + constant IDENTITY-HDR-AT
IDENTITY-HDR-AT BUF:HDR-BYTES + constant BASE-URL-HDR-AT
BASE-URL-HDR-AT BUF:HDR-BYTES + constant URL-HDR-AT
URL-HDR-AT BUF:HDR-BYTES + constant GEN-CONFIG-AT
GEN-CONFIG-AT 1 cells + constant EMBED-CONFIG-AT
EMBED-CONFIG-AT 1 cells + constant JOURNAL-RECORD-AT
JOURNAL-RECORD-AT 1 cells + constant REPLAY-CONTENT-HDR-AT
REPLAY-CONTENT-HDR-AT BUF:HDR-BYTES + constant RESPONSE-HDR-AT
RESPONSE-HDR-AT BUF:HDR-BYTES + constant CONTENT-HDR-AT
CONTENT-HDR-AT BUF:HDR-BYTES + constant ERROR-HDR-AT
ERROR-HDR-AT BUF:HDR-BYTES + constant ERROR-CODE-AT
ERROR-CODE-AT 1 cells + constant KEY-LINE-AT
KEY-LINE-AT 1 cells + constant VECTORS-HDR-AT
VECTORS-HDR-AT BUF:HDR-BYTES + constant PURPOSE-HDR-AT
PURPOSE-HDR-AT BUF:HDR-BYTES + constant PURPOSES-HDR-AT
PURPOSES-HDR-AT BUF:HDR-BYTES + constant PURPOSE-TEXT-HDR-AT
PURPOSE-TEXT-HDR-AT BUF:HDR-BYTES + constant CACHE-KEY-HDR-AT
CACHE-KEY-HDR-AT BUF:HDR-BYTES + constant CACHE-MODE-AT
CACHE-MODE-AT 1 cells + constant RESPONSE-ID-HDR-AT
RESPONSE-ID-HDR-AT BUF:HDR-BYTES + constant CHUNK-HDR-AT
CHUNK-HDR-AT BUF:HDR-BYTES + constant EVENT-TYPES-HDR-AT
EVENT-TYPES-HDR-AT BUF:HDR-BYTES + constant EVENT-TEXT-HDR-AT
EVENT-TEXT-HDR-AT BUF:HDR-BYTES + constant NOTE-HDR-AT
NOTE-HDR-AT BUF:HDR-BYTES + constant OUTCOME-TEXT-HDR-AT
OUTCOME-TEXT-HDR-AT BUF:HDR-BYTES + constant RECORD-TEXT-HDR-AT
RECORD-TEXT-HDR-AT BUF:HDR-BYTES + constant FAULT-TEXT-HDR-AT
FAULT-TEXT-HDR-AT BUF:HDR-BYTES + constant COUNTS-AT
COUNTS-AT TOKENS-BYTES + constant ACCOUNTS-AT
ACCOUNTS-AT LEDGER-BYTES + constant EVENTS-AT
EVENTS-AT STREAM-BYTES + constant ENDING-AT
ENDING-AT RECEIPT-BYTES + constant REPLY-AT
REPLY-AT SERVED-BY-BYTES + constant HASH-AT
\ A purpose entry: the offset and length in the purpose text of its purpose, model,
\ effort and service tier.
8 cells constant PURPOSE-BYTES
\ An event type entry: the offset and length in the event text of an event type, and
\ how many events of it the stream carried.
3 cells constant EVENT-TYPE-BYTES
\ The purpose entry the call in progress uses, plus one, the chat output limit,
\ the chat compaction threshold, then an entry being added.
HASH-AT SHA256-CTX-BYTES + 96 + 7 + 7 invert and constant PICK-AT
PICK-AT 1 cells + constant MAX-OUTPUT-AT
MAX-OUTPUT-AT 1 cells + constant THRESHOLD-AT
THRESHOLD-AT 1 cells + constant PURPOSE-NEW-AT
PURPOSE-NEW-AT PURPOSE-BYTES + constant PLACES-AT
PLACES-AT 1 cells + constant ARENA-BYTES

\ Views a cell that holds a vector.
CAST: >VEC-CELL ( ^u8 -- ^^VEC:vector<u8> )

\ An input's offsets and lengths in the input and vectors buffers. INPUT-RESET
\ keeps PLACES-AT's vector, which grows only past the call's most inputs yet.
STRUCTURE input-place DERIVE addr
   FIELD off n
   FIELD len n
   FIELD vector-off n
   FIELD vector-len n
;STRUCTURE

CAST: >PLACES-CELL ( ^u8 -- ^^VEC:vector<input-place> )

: BYTES-MAKE ( ^u8 -- )
   >VEC-CELL {: cell:^ :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW cell ! ;

\ Fresh storage is zero, so a cell INIT-BUFFERS has not reached holds NULL.
: BYTES-DELETE ( ^u8 -- ) >VEC-CELL @ VEC:DELETE ;

: MAKE-SERVED-BY ( ^u8 -- )
   >SERVED-BY {: s :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW s SERVED-BY-TIER !
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW s SERVED-BY-MODEL ! ;

: DELETE-SERVED-BY ( ^u8 -- )
   >SERVED-BY {: s :}
   s SERVED-BY-TIER @ VEC:DELETE
   s SERVED-BY-MODEL @ VEC:DELETE ;

: MAKE-CAUSE ( ^u8 -- )
   >RECEIPT {: r :}
   HEAP:ALLOCATOR VEC:NEW-BYTES r RECEIPT-CAUSE ! ;

: DELETE-CAUSE ( ^u8 -- ) >RECEIPT RECEIPT-CAUSE @ VEC:DELETE ;

\ ---- the texts open calls share ----

CAST: SHARED>N ( ^shared -- n )
CAST: N>SHARED ( n -- ^shared )

\ The texts held, each keyed by its own key bytes.
TYPED-VARIABLE SHARED-MAP ^n SCRATCH-ONLY
\ Held for the map and a text's count only.
TASK:FACILITY SHARED-LOCK
SHARED-LOCK TASK:FACILITY-INIT

: WITH-SHARED-LOCK ( R [ R -- S ] -- S )
   SHARED-LOCK TASK:GET [: SHARED-LOCK TASK:RELEASE ;] finally ;

: SHARED$ ( ^shared -- str ) SHARED-KEPT @ VEC:BYTES ;

\ Under SHARED-LOCK: the text keyed so, with one holder more, none for none.
: SHARED-HOLD ( str -- nullable<shared> )
   {: key:str :}
   SHARED-MAP @ NULL-PTR = if NULLABLE:NONE exit then
   SHARED-MAP @ key MAP:GET MATCH option
      none OF NULLABLE:NONE ENDOF
      some OF
         N>SHARED {: t:^ :}
         1 t SHARED-USES +!
         t NULLABLE:SOME
      ENDOF
   ;MATCH ;

\ Under SHARED-LOCK: the text keyed as t with one holder more, which is t,
\ entered, when there was none.
: SHARED-ENTER ( ^shared -- ^shared )
   {: t:^ :}
   t SHARED-KEY SPAN:$ {: key:str :}
   key SHARED-HOLD MATCH nullable
      none OF ENDOF
      some OF exit ENDOF
   ;MATCH
   SHARED-MAP HEAP:ALLOCATOR MAP:ROOM
   t SHARED>N SHARED-MAP @ key MAP:SET
   1 t SHARED-USES !
   t ;

: SHARED-FREE ( ^shared -- )
   {: t:^ :}
   t SHARED-KEPT @ VEC:DELETE
   HEAP:ALLOCATOR t ALLOC:DELETE ;

\ Under SHARED-LOCK: one holder of t fewer; whether it was the last, t then
\ off the map.
: SHARED-LEFT? ( ^shared -- bool )
   {: t:^ :}
   -1 t SHARED-USES +!
   t SHARED-USES @ 0 > if false exit then
   SHARED-MAP @ t SHARED-KEY SPAN:$ MAP:REMOVE drop
   true ;

\ Ends the caller's hold of t, which frees t when no other is left.
: SHARED-GIVE ( ^shared -- )
   {: t:^ :}
   [: t SHARED-LEFT? ;] WITH-SHARED-LOCK if t SHARED-FREE then ;

\ Leaves the cell with no text, its hold ended.
: SLOT-GIVE ( ^nullable<shared> -- )
   {: at:^ :}
   at @ {: held :}
   NULLABLE:NONE at !
   held MATCH nullable
      none OF ENDOF
      some OF SHARED-GIVE ENDOF
   ;MATCH ;

\ The bytes of the text the cell holds, empty for none.
: SLOT$ ( ^nullable<shared> -- str )
   @ MATCH nullable
      none OF s" " ENDOF
      some OF SHARED$ ENDOF
   ;MATCH ;

\ The length of the cell's text as it was given, which its key holds; 0 for none.
: SLOT-GIVEN ( ^nullable<shared> -- n )
   @ MATCH nullable
      none OF 0 ENDOF
      some OF SHARED-KEY SPAN:$ STR:DATA 32 + LE:U64@ ENDOF
   ;MATCH ;

: PARTS-GIVE ( ^VEC:vector<part> -- )
   {: v:^ :}
   v VEC:COUNT 0 ?do
      v i VEC:AT PART-TEXT SLOT-GIVE
      v i VEC:AT PART-MIME SLOT-GIVE
      v i VEC:AT PART-NOTED SLOT-GIVE
   loop
   v 0 VEC:RESIZE ;

\ Unmaps the request's journal input, when it has one.
: JOURNAL-DROP ( ^request -- )
   REQUEST-JOURNAL {: a :}
   a MODEL-ALLOCATION:BASE @ MATCH nullable
      none OF exit ENDOF
      some OF ENDOF
   ;MATCH
   a MODEL-ALLOCATION:SIZE @ MEM:BYTES-ALLOC-LEN MEM:RELEASE-BYTES
   NULLABLE:NONE a MODEL-ALLOCATION:BASE ! ;

: MAKE-REQUEST ( ^u8 -- )
   >REQUEST {: q :}
   HEAP:ALLOCATOR 0 [type] part VEC:NEW q REQUEST-PARTS !
   HEAP:ALLOCATOR 0 [type] splice VEC:NEW q REQUEST-SPLICES !
   HEAP:ALLOCATOR 0 [type] str VEC:NEW q REQUEST-PIECES !
   HEAP:ALLOCATOR 0 [type] bool VEC:NEW q REQUEST-CODED ! ;

: DELETE-REQUEST ( ^u8 -- )
   >REQUEST {: q :}
   q REQUEST-SYSTEM SLOT-GIVE
   q REQUEST-FORM SLOT-GIVE
   q REQUEST-PARTS @ {: v:^ :}
   v NULL-PTR <> if v PARTS-GIVE then
   v VEC:DELETE
   q REQUEST-SPLICES @ VEC:DELETE
   q REQUEST-PIECES @ VEC:DELETE
   q REQUEST-CODED @ VEC:DELETE
   q JOURNAL-DROP ;

\ A call is open while its arena has a base.
: OPEN-BASE ( ^call -- ^u8 )
   MODEL-CALL:ARENA MODEL-ALLOCATION:BASE @ MATCH nullable
      none OF E-STATE throw ENDOF
      some OF ENDOF
   ;MATCH ;

: INIT-BUFFERS ( ^call -- )
   {: c :}
   c OPEN-BASE {: base:^ :}
   base GEN-HDR-AT + CELL-VIEW 64 BUF:N>BLEN BUF:INIT
   base EMBED-HDR-AT + CELL-VIEW 64 BUF:N>BLEN BUF:INIT
   base KEY-SPEC-HDR-AT + CELL-VIEW 64 BUF:N>BLEN BUF:INIT
   base ITEMS-HDR-AT + CELL-VIEW SCRATCH-INITIAL BUF:N>BLEN BUF:INIT
   base DRAFT-AT + BYTES-MAKE
   base MESSAGE-AT + MAKE-REQUEST
   base INPUT-HDR-AT + CELL-VIEW 256 BUF:N>BLEN BUF:INIT
   base EFFORT-HDR-AT + CELL-VIEW 32 BUF:N>BLEN BUF:INIT
   base TIER-HDR-AT + CELL-VIEW 32 BUF:N>BLEN BUF:INIT
   base ENDING-AT + MAKE-CAUSE
   base REPLY-AT + MAKE-SERVED-BY
   base ENDPOINT-HDR-AT + CELL-VIEW 128 BUF:N>BLEN BUF:INIT
   base IDENTITY-HDR-AT + CELL-VIEW 128 BUF:N>BLEN BUF:INIT
   base BASE-URL-HDR-AT + CELL-VIEW 128 BUF:N>BLEN BUF:INIT
   base URL-HDR-AT + CELL-VIEW 128 BUF:N>BLEN BUF:INIT
   base GEN-CONFIG-AT + BYTES-MAKE
   base EMBED-CONFIG-AT + BYTES-MAKE
   base JOURNAL-RECORD-AT + BYTES-MAKE
   base REPLAY-CONTENT-HDR-AT + CELL-VIEW 256 BUF:N>BLEN BUF:INIT
   base RESPONSE-HDR-AT + CELL-VIEW SCRATCH-INITIAL BUF:N>BLEN BUF:INIT
   base CONTENT-HDR-AT + CELL-VIEW SCRATCH-INITIAL BUF:N>BLEN BUF:INIT
   base ERROR-HDR-AT + CELL-VIEW 64 BUF:N>BLEN BUF:INIT
   base ERROR-CODE-AT + BYTES-MAKE
   HEAP:WIPING 0 [type] u8 VEC:NEW base KEY-LINE-AT + >VEC-CELL !
   base VECTORS-HDR-AT + CELL-VIEW SCRATCH-INITIAL BUF:N>BLEN BUF:INIT
   base PURPOSE-HDR-AT + CELL-VIEW 64 BUF:N>BLEN BUF:INIT
   HEAP:ALLOCATOR 0 [type] input-place VEC:NEW base PLACES-AT + >PLACES-CELL !
   base PURPOSES-HDR-AT + CELL-VIEW PURPOSE-BYTES BUF:N>BLEN BUF:INIT
   base PURPOSE-TEXT-HDR-AT + CELL-VIEW 64 BUF:N>BLEN BUF:INIT
   base CACHE-KEY-HDR-AT + CELL-VIEW 64 BUF:N>BLEN BUF:INIT
   base CACHE-MODE-AT + BYTES-MAKE
   base RESPONSE-ID-HDR-AT + CELL-VIEW 64 BUF:N>BLEN BUF:INIT
   base CHUNK-HDR-AT + CELL-VIEW CHUNK-BYTES BUF:N>BLEN BUF:INIT
   base EVENT-TYPES-HDR-AT + CELL-VIEW EVENT-TYPE-BYTES BUF:N>BLEN BUF:INIT
   base EVENT-TEXT-HDR-AT + CELL-VIEW 64 BUF:N>BLEN BUF:INIT
   base NOTE-HDR-AT + CELL-VIEW 64 BUF:N>BLEN BUF:INIT
   base OUTCOME-TEXT-HDR-AT + CELL-VIEW SCRATCH-INITIAL BUF:N>BLEN BUF:INIT
   base RECORD-TEXT-HDR-AT + CELL-VIEW SCRATCH-INITIAL BUF:N>BLEN BUF:INIT
   base FAULT-TEXT-HDR-AT + CELL-VIEW SCRATCH-INITIAL BUF:N>BLEN BUF:INIT ;

: DISPOSE-BUFFERS ( ^u8 -- )
   {: base:^ :}
   base GEN-HDR-AT + CELL-VIEW BUF:DISPOSE
   base EMBED-HDR-AT + CELL-VIEW BUF:DISPOSE
   base KEY-SPEC-HDR-AT + CELL-VIEW BUF:DISPOSE
   base ITEMS-HDR-AT + CELL-VIEW BUF:DISPOSE
   base DRAFT-AT + BYTES-DELETE
   base MESSAGE-AT + DELETE-REQUEST
   base INPUT-HDR-AT + CELL-VIEW BUF:DISPOSE
   base EFFORT-HDR-AT + CELL-VIEW BUF:DISPOSE
   base TIER-HDR-AT + CELL-VIEW BUF:DISPOSE
   base ENDING-AT + DELETE-CAUSE
   base REPLY-AT + DELETE-SERVED-BY
   base ENDPOINT-HDR-AT + CELL-VIEW BUF:DISPOSE
   base IDENTITY-HDR-AT + CELL-VIEW BUF:DISPOSE
   base BASE-URL-HDR-AT + CELL-VIEW BUF:DISPOSE
   base URL-HDR-AT + CELL-VIEW BUF:DISPOSE
   base GEN-CONFIG-AT + BYTES-DELETE
   base EMBED-CONFIG-AT + BYTES-DELETE
   base JOURNAL-RECORD-AT + BYTES-DELETE
   base REPLAY-CONTENT-HDR-AT + CELL-VIEW BUF:DISPOSE
   base RESPONSE-HDR-AT + CELL-VIEW BUF:DISPOSE
   base CONTENT-HDR-AT + CELL-VIEW BUF:DISPOSE
   base ERROR-HDR-AT + CELL-VIEW BUF:DISPOSE
   base ERROR-CODE-AT + BYTES-DELETE
   base KEY-LINE-AT + BYTES-DELETE
   base VECTORS-HDR-AT + CELL-VIEW BUF:DISPOSE
   base PURPOSE-HDR-AT + CELL-VIEW BUF:DISPOSE
   base PLACES-AT + >PLACES-CELL @ VEC:DELETE
   base PURPOSES-HDR-AT + CELL-VIEW BUF:DISPOSE
   base PURPOSE-TEXT-HDR-AT + CELL-VIEW BUF:DISPOSE
   base CACHE-KEY-HDR-AT + CELL-VIEW BUF:DISPOSE
   base CACHE-MODE-AT + BYTES-DELETE
   base RESPONSE-ID-HDR-AT + CELL-VIEW BUF:DISPOSE
   base CHUNK-HDR-AT + CELL-VIEW BUF:DISPOSE
   base EVENT-TYPES-HDR-AT + CELL-VIEW BUF:DISPOSE
   base EVENT-TEXT-HDR-AT + CELL-VIEW BUF:DISPOSE
   base NOTE-HDR-AT + CELL-VIEW BUF:DISPOSE
   base OUTCOME-TEXT-HDR-AT + CELL-VIEW BUF:DISPOSE
   base RECORD-TEXT-HDR-AT + CELL-VIEW BUF:DISPOSE
   base FAULT-TEXT-HDR-AT + CELL-VIEW BUF:DISPOSE ;

: STORAGE ( ^call -- SPAN:span<u8> )
   {: c :}
   c OPEN-BASE c MODEL-CALL:ARENA MODEL-ALLOCATION:SIZE @
   MEM:BYTES-ALLOC-LEN MEM:ALLOCATION>SPAN ;

: REGION ( ^call n n -- SPAN:span<u8> )
   {: c off:n size:n :}
   c STORAGE off size SPAN:SUB ;

: SCRATCH-BASE-CELL ( ^call -- ^n )
   SCRATCH-BASE-AT 1 cells REGION SPAN:$ STR:DATA CELL-VIEW ;

: HEADER ( ^call n -- ^n )
   {: c off:n :}
   c off BUF:HDR-BYTES REGION SPAN:$ STR:DATA CELL-VIEW ;

: BYTES-AT ( ^call n -- ^VEC:vector<u8> )
   {: c off:n :}
   c off 1 cells REGION SPAN:$ STR:DATA >VEC-CELL @ ;

: GEN-BUF ( ^call -- ^n ) GEN-HDR-AT HEADER ;
: EMBED-BUF ( ^call -- ^n ) EMBED-HDR-AT HEADER ;
: KEY-SPEC-BUF ( ^call -- ^n ) KEY-SPEC-HDR-AT HEADER ;
: REQUEST ( ^call -- ^request )
   MESSAGE-AT REQUEST-BYTES REGION SPAN:$ STR:DATA >REQUEST ;
\ The history items as given, joined by single commas.
: ITEMS-BUF ( ^call -- ^n ) ITEMS-HDR-AT HEADER ;
\ The call's own JSON of the body or journal input last built, with none of its
\ splices.
: DRAFT-BYTES ( ^call -- ^VEC:vector<u8> )
   DRAFT-AT BYTES-AT ;
: INPUT-BUF ( ^call -- ^n ) INPUT-HDR-AT HEADER ;
: EFFORT-BUF ( ^call -- ^n ) EFFORT-HDR-AT HEADER ;
\ The service tier generation requests without a purpose entry name.
: TIER-BUF ( ^call -- ^n ) TIER-HDR-AT HEADER ;
: ENDPOINT-BUF ( ^call -- ^n ) ENDPOINT-HDR-AT HEADER ;
: IDENTITY-BUF ( ^call -- ^n ) IDENTITY-HDR-AT HEADER ;
: BASE-URL-BUF ( ^call -- ^n ) BASE-URL-HDR-AT HEADER ;
: URL-BUF ( ^call -- ^n ) URL-HDR-AT HEADER ;
: GEN-CONFIG-BYTES ( ^call -- ^VEC:vector<u8> )
   GEN-CONFIG-AT BYTES-AT ;
: EMBED-CONFIG-BYTES ( ^call -- ^VEC:vector<u8> )
   EMBED-CONFIG-AT BYTES-AT ;
\ The record get gives or REPLAY takes until it is restored, then the text
\ record or put is given while that runs: a restored call runs neither.
: JOURNAL-RECORD-BYTES ( ^call -- ^VEC:vector<u8> )
   JOURNAL-RECORD-AT BYTES-AT ;
: REPLAY-CONTENT-BUF ( ^call -- ^n ) REPLAY-CONTENT-HDR-AT HEADER ;
: RESPONSE-BUF ( ^call -- ^n ) RESPONSE-HDR-AT HEADER ;
: CONTENT-BUF ( ^call -- ^n ) CONTENT-HDR-AT HEADER ;
\ The last failed reply's provider message.
: ERROR-BUF ( ^call -- ^n ) ERROR-HDR-AT HEADER ;
\ The last failed reply's error code, empty when the reply named none.
: ERROR-CODE-BYTES ( ^call -- ^VEC:vector<u8> )
   ERROR-CODE-AT BYTES-AT ;
\ The KEY-LINE-AT cell holds the key line's vector.
: KEY-LINE-BUF ( ^call -- ^VEC:vector<u8> )
   KEY-LINE-AT 1 cells REGION SPAN:$ STR:DATA >VEC-CELL @ ;
: VECTORS-BUF ( ^call -- ^n ) VECTORS-HDR-AT HEADER ;
: PURPOSE-BUF ( ^call -- ^n ) PURPOSE-HDR-AT HEADER ;
: PURPOSES-BUF ( ^call -- ^n ) PURPOSES-HDR-AT HEADER ;
: PURPOSE-TEXT-BUF ( ^call -- ^n ) PURPOSE-TEXT-HDR-AT HEADER ;
\ The event types the call's stream carried, one entry each in first-seen order.
: EVENT-TYPES-BUF ( ^call -- ^n ) EVENT-TYPES-HDR-AT HEADER ;
: EVENT-TEXT-BUF ( ^call -- ^n ) EVENT-TEXT-HDR-AT HEADER ;
: CACHE-KEY-BUF ( ^call -- ^n ) CACHE-KEY-HDR-AT HEADER ;
\ The prompt cache mode chat requests name, empty for none.
: CACHE-MODE-BYTES ( ^call -- ^VEC:vector<u8> )
   CACHE-MODE-AT BYTES-AT ;
\ The id of the call's response, empty until its reply names it.
: RESPONSE-ID-BUF ( ^call -- ^n ) RESPONSE-ID-HDR-AT HEADER ;
\ The bytes of the event stream's last read.
: CHUNK-BUF ( ^call -- ^n ) CHUNK-HDR-AT HEADER ;
\ The text LOG-NOTE! names the call's work with.
: NOTE-BUF ( ^call -- ^n ) NOTE-HDR-AT HEADER ;
\ The REASON text of the call's outcome; of its recorder fault; of the fault
\ that spoiled its reply.
: OUTCOME-TEXT-BUF ( ^call -- ^n ) OUTCOME-TEXT-HDR-AT HEADER ;
: RECORD-TEXT-BUF ( ^call -- ^n ) RECORD-TEXT-HDR-AT HEADER ;
: FAULT-TEXT-BUF ( ^call -- ^n ) FAULT-TEXT-HDR-AT HEADER ;
\ A buffer's whole capacity. Writers that keep their own length write here.
: HELD ( ^n -- SPAN:span<u8> )
   {: buf:^ :}
   buf BUF:SPAN$ drop buf BUF:CAP@ BUF:BLEN>N SPAN:MAKE ;
\ The buffer's capacity, at least need bytes, for writing afresh: the bytes it
\ held are not kept.
: ROOM ( n ^n -- SPAN:span<u8> )
   {: need:n buf:^ :}
   buf BUF:CLEAR
   buf need BUF:N>BLEN BUF:ENSURE
   buf HELD ;
\ The text in place of buf's bytes; the text after them.
: REPLACE$ ( str ^n -- )
   {: s:str buf:^ :}
   s STR:DATA s STR:LEN BUF:N>BLEN buf BUF:REPLACE ;
: APPEND$ ( str ^n -- )
   {: s:str buf:^ :}
   s STR:DATA s STR:LEN BUF:N>BLEN buf BUF:APPEND-SPAN ;
: TOKENS ( ^call -- ^tokens )
   COUNTS-AT TOKENS-BYTES REGION SPAN:$ STR:DATA >TOKENS ;
: LEDGER ( ^call -- ^ledger )
   ACCOUNTS-AT LEDGER-BYTES REGION SPAN:$ STR:DATA >LEDGER ;
: STREAM ( ^call -- ^stream )
   EVENTS-AT STREAM-BYTES REGION SPAN:$ STR:DATA >STREAM ;
: RECEIPT ( ^call -- ^receipt )
   ENDING-AT RECEIPT-BYTES REGION SPAN:$ STR:DATA >RECEIPT ;
: SERVED-BY ( ^call -- ^served-by )
   REPLY-AT SERVED-BY-BYTES REGION SPAN:$ STR:DATA >SERVED-BY ;
\ Keeps in buf the text of n, a code just caught: REASON:TEXT$ holds it only
\ until the task's next REASON:THROW.
: CAUGHT-TEXT! ( n ^n -- )
   {: code:n buf:^ :}
   code REASON:TEXT$ {: t:str :}
   t buf REPLACE$ ;
\ Keeps n as the call's outcome with its text: a code just caught, or
\ E-CANCELLED, which has none; a throw keeping the text leaves n with none.
: OUTCOME! ( n ^call -- )
   {: code:n c :}
   c OUTCOME-TEXT-BUF BUF:CLEAR
   code c RECEIPT RECEIPT-OUTCOME !
   code c OUTCOME-TEXT-BUF CAUGHT-TEXT! ;
\ Throws the call's outcome, if any, with the text it keeps.
: OUTCOME-THROW ( ^call -- )
   {: c :}
   c RECEIPT RECEIPT-OUTCOME @ {: fault:n :}
   fault 0= if exit then
   c OUTCOME-TEXT-BUF BUF:SPAN$ BUF:BLEN>N >str fault REASON:THROW ;
\ A sha256 context, then the digest, then its hex.
: HASH-SPAN ( ^call -- SPAN:span<u8> )
   HASH-AT SHA256-CTX-BYTES 96 + REGION ;
: HASH-WORK ( ^call -- ^u8 ) HASH-SPAN SPAN:$ STR:DATA ;
: LABEL$ ( ^call -- str )
   {: c :}
   c PURPOSE-BUF HELD c LEDGER LEDGER-LABEL-U @ SPAN:TAKE SPAN:$ ;
\ The purpose PURPOSE! left pending, empty when none is.
: PENDING$ ( ^call -- str )
   {: c :}
   c PURPOSE-BUF HELD c LEDGER LEDGER-PENDING-U @ SPAN:TAKE SPAN:$ ;
\ The wall clock's ms since the epoch.
: EPOCH-MS ( -- n ) epoch-ns TIME:NS-PER-MS / ;
\ The request is leaving for the backend: from here on the call is recorded,
\ timed from the TIME:MONO-NS started and its epoch ms at.
: DISPATCHED ( n n ^call -- )
   LEDGER {: started:n at:n l :}
   true l LEDGER-DISPATCHED !
   started l LEDGER-STARTED-NS !
   at l LEDGER-STARTED-AT ! ;
: PLACES ( ^call -- ^VEC:vector<input-place> )
   PLACES-AT 1 cells REGION SPAN:$ STR:DATA >PLACES-CELL @ ;
: PLACE ( ^call n -- ^input-place )
   {: c idx:n :}
   c PLACES idx VEC:AT ;
: INPUT-OFF ( ^call n -- ^n ) PLACE INPUT-PLACE-OFF ;
: INPUT-LEN ( ^call n -- ^n ) PLACE INPUT-PLACE-LEN ;
: VECTOR-OFF ( ^call n -- ^n ) PLACE INPUT-PLACE-VECTOR-OFF ;
: VECTOR-LEN ( ^call n -- ^n ) PLACE INPUT-PLACE-VECTOR-LEN ;

: PURPOSE-COUNT ( ^call -- n ) PURPOSES-BUF BUF:LEN@ BUF:BLEN>N PURPOSE-BYTES / ;
\ The purpose entry the call in progress uses, plus one; 0 is none.
: PICK-CELL ( ^call -- ^n )
   PICK-AT 1 cells REGION SPAN:$ STR:DATA CELL-VIEW ;
\ The most output tokens a chat request asks for; 0 asks for no limit.
: MAX-OUTPUT-CELL ( ^call -- ^n )
   MAX-OUTPUT-AT 1 cells REGION SPAN:$ STR:DATA CELL-VIEW ;
\ The input tokens past which a chat request asks the provider to compact; 0
\ asks for none.
: THRESHOLD-CELL ( ^call -- ^n )
   THRESHOLD-AT 1 cells REGION SPAN:$ STR:DATA CELL-VIEW ;
\ Cell k of the purpose entry being added.
: PURPOSE-NEW ( n ^call -- ^n )
   {: k:n c :}
   c PURPOSE-NEW-AT k cells + 1 cells REGION SPAN:$ STR:DATA CELL-VIEW ;
\ Cell k of purpose entry idx.
: PURPOSE-CELL ( n n ^call -- n )
   {: idx:n k:n c :}
   c PURPOSES-BUF BUF:SPAN idx PURPOSE-BYTES * k cells + 1 cells SPAN:SUB
   SPAN:$ STR:DATA CELL-VIEW @ ;
\ Field 0, 1, 2 or 3 of purpose entry idx: its purpose, model, effort or service tier.
: ENTRY$ ( n n ^call -- str )
   {: idx:n field:n c :}
   c PURPOSE-TEXT-BUF BUF:SPAN
   idx field 2 * c PURPOSE-CELL idx field 2 * 1+ c PURPOSE-CELL SPAN:SUB SPAN:$ ;
\ Adds field k of the entry being added to the purpose text.
: PURPOSE-TEXT+ ( str n ^call -- )
   {: s:str k:n c :}
   c PURPOSE-TEXT-BUF BUF:LEN@ BUF:BLEN>N k 2 * c PURPOSE-NEW !
   s STR:LEN k 2 * 1+ c PURPOSE-NEW !
   s c PURPOSE-TEXT-BUF APPEND$ ;
\ The entry of the purpose, plus one; 0 is none.
: FIND-PURPOSE ( str ^call -- n )
   {: s:str c :}
   c PURPOSE-COUNT 0 ?do
      i 0 c ENTRY$ s STR:= if i 1+ unloop exit then
   loop 0 ;

: EVENT-TYPE-COUNT ( ^call -- n )
   EVENT-TYPES-BUF BUF:LEN@ BUF:BLEN>N EVENT-TYPE-BYTES / ;
\ Cell k of event type entry idx.
: EVENT-CELL ( n n ^call -- ^n )
   {: idx:n k:n c :}
   c EVENT-TYPES-BUF BUF:SPAN idx EVENT-TYPE-BYTES * k cells + 1 cells SPAN:SUB
   SPAN:$ STR:DATA CELL-VIEW ;
: EVENT-TYPE$ ( n ^call -- str )
   {: idx:n c :}
   c EVENT-TEXT-BUF BUF:SPAN idx 0 c EVENT-CELL @ idx 1 c EVENT-CELL @ SPAN:SUB
   SPAN:$ ;
\ Counts one event of the type, adding its entry the first time it is seen.
: COUNT-EVENT ( str ^call -- )
   {: s:str c :}
   c EVENT-TYPE-COUNT {: seen:n :}
   seen seen 0 ?do i c EVENT-TYPE$ s STR:= if drop i leave then loop {: idx:n :}
   idx seen = if
      c EVENT-TEXT-BUF BUF:LEN@ BUF:BLEN>N {: off:n :}
      s c EVENT-TEXT-BUF APPEND$
      c EVENT-TYPES-BUF EVENT-TYPE-BYTES BUF:N>BLEN BUF:GROW SPAN:$ STR:DATA CELL-VIEW
      {: entry:^ :}
      off entry !  s STR:LEN entry 1 cells + !  0 entry 2 cells + !
   then
   1 idx 2 c EVENT-CELL +!
   idx c STREAM STREAM-LAST ! ;

: BUFFER$ ( ^n -- str ) BUF:SPAN$ BUF:BLEN>N >str ;
\ The generation model, effort and tier: the purpose entry's when the latest call
\ or JOURNAL-INPUT$ selected one, else the call's own.
: GEN$ ( ^call -- str )
   {: c :}
   c PICK-CELL @ {: r:n :}
   r 0<> if r 1- 1 c ENTRY$ exit then
   c GEN-BUF BUFFER$ ;
: EMBED-MODEL$ ( ^call -- str ) EMBED-BUF BUFFER$ ;
: KEY-SPEC$ ( ^call -- str ) KEY-SPEC-BUF BUFFER$ ;
\ The instructions as a JSON string, empty when none are set.
: SYSTEM$ ( ^call -- str ) REQUEST REQUEST-SYSTEM SLOT$ ;
: FORM$ ( ^call -- str ) REQUEST REQUEST-FORM SLOT$ ;
: ITEMS$ ( ^call -- str ) ITEMS-BUF BUFFER$ ;
\ The bytes of the request body last built.
: BODY-LEN ( ^call -- n ) REQUEST REQUEST-BODY-U @ ;
: EFFORT$ ( ^call -- str )
   {: c :}
   c PICK-CELL @ {: r:n :}
   r 0<> if r 1- 2 c ENTRY$ exit then
   c EFFORT-BUF BUFFER$ ;
: CACHE-KEY$ ( ^call -- str ) CACHE-KEY-BUF BUFFER$ ;
: CACHE-MODE$ ( ^call -- str ) CACHE-MODE-BYTES VEC:BYTES ;
: RESPONSE-ID$ ( ^call -- str ) RESPONSE-ID-BUF BUFFER$ ;
: NOTE$ ( ^call -- str ) NOTE-BUF BUFFER$ ;
\ Whether the call's sends name its tier: not once its tier machine resumes
\ to send at the standard tier, sends there or is done.
: TIER-NAMED? ( ^call -- bool )
   RECEIPT RECEIPT-TIER @ MATCH tier-step
      preferred OF true ENDOF
      resuming OF false ENDOF
      standard OF false ENDOF
      done OF false ENDOF
   ;MATCH ;
: TIER$ ( ^call -- str )
   {: c :}
   c TIER-NAMED? 0= if s" " exit then
   c PICK-CELL @ {: r:n :}
   r 0<> if r 1- 3 c ENTRY$ exit then
   c TIER-BUF BUFFER$ ;
: ENDPOINT$ ( ^call -- str ) ENDPOINT-BUF BUFFER$ ;
: IDENTITY$ ( ^call -- str ) IDENTITY-BUF BUFFER$ ;
: BASE-URL$ ( ^call -- str ) BASE-URL-BUF BUFFER$ ;
: GEN-CONFIG$ ( ^call -- str ) GEN-CONFIG-BYTES VEC:BYTES ;
: EMBED-CONFIG$ ( ^call -- str ) EMBED-CONFIG-BYTES VEC:BYTES ;
\ The journal input, empty while there is none.
: JOURNAL-INPUT-SPAN$ ( ^call -- str )
   REQUEST REQUEST-JOURNAL {: a :}
   a MODEL-ALLOCATION:BASE @ MATCH nullable
      none OF s" " ENDOF
      some OF a MODEL-ALLOCATION:SIZE @ >str ENDOF
   ;MATCH ;
: JOURNAL-RECORD$ ( ^call -- str ) JOURNAL-RECORD-BYTES VEC:BYTES ;
: REPLAY-CONTENT$ ( ^call -- str ) REPLAY-CONTENT-BUF BUFFER$ ;
\ The last reply's body, empty when its stream ended before its response did.
: RESPONSE$ ( ^call -- str )
   {: c :}
   c RESPONSE-BUF HELD c MODEL-CALL:RESPONSE-U @ SPAN:TAKE SPAN:$ ;

: REQUIRE-OPEN ( ^call -- ) OPEN-BASE drop ;

: IDLE! ( ^call -- ) construct call-state idle swap MODEL-CALL:STATE ! ;


\ The setters that keep the finished request run it.
: REQUIRE-REST ( ^call -- )
   {: c :}
   c REQUIRE-OPEN
   c MODEL-CALL:STATE @ MATCH call-state
      idle OF ENDOF
      prepared OF ENDOF
      started OF E-STATE throw ENDOF
      landed OF E-STATE throw ENDOF
   ;MATCH ;


\ Whether a kind's call runs the generation configuration: a chat, a count and
\ a compaction do.
: GENERATES? ( call-kind -- bool )
   MATCH call-kind
      chat OF true ENDOF
      embed OF false ENDOF
      tally OF true ENDOF
      compaction OF true ENDOF
   ;MATCH ;

\ Whether a kind's generation configuration and journal input carry the effort,
\ and its journal input the form: a chat's and a count's do, a compaction's and
\ an embedding's do not.
: SHAPED? ( call-kind -- bool )
   MATCH call-kind
      chat OF true ENDOF
      embed OF false ENDOF
      tally OF true ENDOF
      compaction OF false ENDOF
   ;MATCH ;

\ Whether a kind's journal input names the output limit and the compaction
\ threshold: a chat's alone.
: LIMITED? ( call-kind -- bool )
   MATCH call-kind
      chat OF true ENDOF
      embed OF false ENDOF
      tally OF false ENDOF
      compaction OF false ENDOF
   ;MATCH ;


\ Whether kind k's configuration is the one the last call restored from a
\ journal record, with no setter of it since: the record's kind builds the
\ configuration k builds.
: REPLAYED? ( call-kind ^call -- bool )
   {: k:call-kind c :}
   c MODEL-CALL:REPLAY-KIND @ MATCH option
      none OF false ENDOF
      some OF
         dup GENERATES? bool>n k GENERATES? bool>n =
         swap SHAPED? bool>n k SHAPED? bool>n = and
      ENDOF
   ;MATCH ;

\ Drops a generation configuration the last call restored from a journal
\ record: a setter changed what generation calls send.
: FORGET-GEN-REPLAY ( ^call -- )
   {: c :}
   c MODEL-CALL:REPLAY-KIND @ MATCH option
      none OF ENDOF
      some OF GENERATES? if OPTION:NONE c MODEL-CALL:REPLAY-KIND ! then ENDOF
   ;MATCH ;


: REQUIRE-BUILDING ( ^call -- )
   MODEL-CALL:CHAT-INPUT @ MATCH input-state
      none OF E-STATE throw ENDOF
      building OF ENDOF
      broken OF E-STATE throw ENDOF
      finished OF E-STATE throw ENDOF
   ;MATCH ;


\ Makes a call idle and answers whether JOURNAL-INPUT$ had finished its
\ request, which stays finished for START to send.
: TAKE-PREPARED ( ^call -- bool )
   {: c :}
   c REQUIRE-OPEN
   c MODEL-CALL:STATE @ MATCH call-state
      idle OF false ENDOF
      prepared OF true ENDOF
      started OF E-STATE throw ENDOF
      landed OF E-STATE throw ENDOF
   ;MATCH
   c IDLE! ;

\ Drops the request JOURNAL-INPUT$ finished, if any, and the journal input, and
\ answers whether there was one; JOURNAL-INPUT$ names the words that discard it.
: UNPREPARE ( ^call -- bool )
   {: c :}
   c TAKE-PREPARED dup if
      construct input-state none c MODEL-CALL:CHAT-INPUT !
   then
   false c LEDGER LEDGER-REQUEST-HELD !
   c REQUEST JOURNAL-DROP ;

: PUT$ ( ^u8 str -- ^u8 ) {: at:^ s:str :} s STR:DATA at s STR:LEN BYTE-COPY  at s STR:LEN + ;

: EMPTY$ ( -- str ) s" an empty text" ;

\ Writes `, found ` with the found text quoted, an empty one as `an empty text`,
\ then `; `, which the fix follows.
: FOUND-FIX ( str -- )
   {: fs:str :}
   REASON:FOUND
   fs STR:LEN 0= if EMPTY$ REASON:APPEND else fs false REASON:QUOTE then
   REASON:FIX ;

\ FOUND-FIX of the found text, then the fix; throws E-CONFIG with the text.
: REJECT-TAIL ( str str -- )
   {: fs:str xs:str :}
   fs FOUND-FIX xs REASON:APPEND
   E-CONFIG REASON:STOP ;

\ Throws E-CONFIG with the text `expected <e>, found `<f>`; <fix>`, an empty f
\ found as `an empty text`.
: CONFIG-REJECT ( str str str -- )
   {: es:str fs:str xs:str :}
   REASON:OPEN REASON:EXPECTED es REASON:APPEND
   fs xs REJECT-TAIL ;

\ Throws E-CONFIG with the text `<name> <text>`.
: NAMED-THROW ( str str -- )
   {: ns:str ts:str :}
   REASON:OPEN ns REASON:APPEND s"  " REASON:APPEND ts REASON:APPEND
   E-CONFIG REASON:STOP ;

: REDACTED$ ( -- str ) s" <redacted>" ;

\ A byte a URL scheme may hold (RFC 3986 section 3.1).
: SCHEME-BYTE? ( n -- bool )
   {: b:n :}
   b [char] a >= b [char] z <= and  b [char] A >= b [char] Z <= and or
   b [char] 0 >= b [char] 9 <= and or
   b [char] + = or  b [char] - = or  b [char] . = or ;

\ The index past a leading scheme and its `://`, else 0.
: AUTHORITY-AT ( str -- n )
   {: s:str :}
   s STR:LEN 3 - 0 max 0 ?do
      s STR:DATA i + c@ {: b:n :}
      b [char] : = if
         i 0 > s STR:DATA i + 1+ c@ [char] / = and s STR:DATA i + 2 + c@ [char] / = and
         if i 3 + else 0 then unloop exit
      then
      b SCHEME-BYTE? 0= if 0 unloop exit then
   loop 0 ;

\ The index of the URL's first `?` or `#`, its length when it has neither.
: QUERY-AT ( str -- n )
   {: s:str :}
   s STR:LEN 0 ?do
      s STR:DATA i + c@ {: b:n :}
      b [char] ? = b [char] # = or if i unloop exit then
   loop s STR:LEN ;

\ The index past the URL's last `@`, 0 when it has none.
: USERINFO-END ( str -- n )
   {: s:str :}
   0 s STR:LEN 0 ?do s STR:DATA i + c@ [char] @ = if drop i 1+ then loop ;

: REDACTED-SCOPE ( str str n n n n str ^u8 NUMBER:alloc-byte-len -- )
   drop {: es:str fs:str at:n end:n q0:n q:n xs:str buf:^ :}
   buf end 0<> if fs STR:DATA at >str PUT$ REDACTED$ PUT$ s" @" PUT$ then
   fs STR:DATA end + q end - >str PUT$
   q fs STR:LEN < if
      q0 end >= if fs STR:DATA q + 1 >str PUT$ then REDACTED$ PUT$
   then
   buf - {: ru:n :}
   es buf ru >str xs CONFIG-REJECT ;

\ CONFIG-REJECT, the found URL's bytes past its scheme to its last `@` and from
\ its first `?` or `#` written `<redacted>`.
: URL-REJECT ( str str str -- )
   {: es:str fs:str xs:str :}
   fs AUTHORITY-AT {: at:n :}
   fs USERINFO-END {: end:n :}
   fs QUERY-AT {: q0:n :}
   q0 end max {: q:n :}
   end 0= q fs STR:LEN = and if es fs xs CONFIG-REJECT then
   es fs at end q0 q xs
   fs STR:LEN REDACTED$ STR:LEN 1+ 2 * + MEM:BYTES-ALLOC-LEN
   [: REDACTED-SCOPE ;] MEM:WITH-BYTES ;

\ Rejects a first text that is empty; the second names it as the rejection's
\ expected text.
: REQUIRE-SOME ( str str -- )
   {: s:str ns:str :}
   s STR:LEN 0= if
      ns s STR:DATA 0 >str s" pass a text of 1 byte or more" CONFIG-REJECT
   then ;

\ Stores the text REQUIRE-SOME passes in buf.
: REPLACE-SOME ( str str ^n -- )
   {: s:str ns:str buf:^ :}
   s ns REQUIRE-SOME
   s buf REPLACE$ ;

: SCRATCH-TARGET ( n ^call -- n )
   {: used:n c :}
   c SCRATCH-BASE-CELL @
   begin dup used < while 2 * repeat ;

\ Clears buf for a use of used bytes. One whose capacity is above the smallest
\ doubling of the scratch base that holds them is shrunk to that doubling, the
\ room a past use took given back; a shrink that throws leaves buf cleared.
: RESET-SIZED ( ^n n ^call -- )
   {: buf:^ used:n c :}
   used c SCRATCH-TARGET {: target:n :}
   buf BUF:CAP@ BUF:BLEN>N target > if
      buf BUF:CLEAR  buf target BUF:N>BLEN BUF:RESIZE
   else
      buf BUF:CLEAR
   then ;

: RESET-SCRATCH ( ^n ^call -- )
   {: buf:^ c :}
   buf buf BUF:LEN@ BUF:BLEN>N c RESET-SIZED ;

\ Empties v as RESET-SIZED clears a buffer for a use of the bytes v holds.
: RESET-BYTES ( ^VEC:vector<u8> ^call -- )
   {: v:^ c :}
   v VEC:COUNT c SCRATCH-TARGET {: target:n :}
   v 0 VEC:RESIZE
   v VEC:CAP target > if v target VEC:TRIM-N then ;

\ The text's key, valid until HASH-WORK's next use: the SHA-256 of its bytes as
\ given, their count, and whether it is kept quoted as a JSON string.
: SHARED-KEY$ ( str bool ^call -- str )
   {: s:str quoted:bool c :}
   c HASH-WORK {: w :}
   w SHA256-CTX-BYTES + {: key:^ :}
   w s key SHA256-IN
   s STR:LEN key 32 + LE:U64!
   quoted bool>n key 40 + LE:U64!
   key SHARED-KEY-BYTES >str ;

: SHARED-FILL ( str bool ^VEC:vector<u8> ^call -- )
   {: s:str quoted:bool v:^ c :}
   quoted if
      c MODEL-CALL:BODY-W v JSON:OPEN s JSON:WRITE-STRING JSON:CLOSE
   else
      s v VEC:APPEND
   then
   v v VEC:COUNT VEC:TRIM-N ;

\ A text of its own for the key, with no holder and off the map.
: SHARED-NEW ( str bool str ^call -- ^shared )
   {: s:str quoted:bool key:str c :}
   HEAP:ALLOCATOR VEC:NEW-BYTES {: v:^ :}
   [: s quoted v c SHARED-FILL
      HEAP:ALLOCATOR [type] shared ALLOC:NEW ;] catch {: code:n :}
   code 0<> if v VEC:DELETE code throw then
   {: t:^ :}
   key t SHARED-KEY SPAN:COPY
   0 t SHARED-USES !
   v t SHARED-KEPT !
   t ;

\ The one copy of the text open calls hold, held for the caller until
\ SHARED-GIVE. A text no call holds is copied outside the lock, so of two calls
\ that bring it at once the later drops its copy.
: SHARED-TAKE ( str bool ^call -- ^shared )
   {: s:str quoted:bool c :}
   s quoted c SHARED-KEY$ {: key:str :}
   [: key SHARED-HOLD ;] WITH-SHARED-LOCK MATCH nullable
      none OF ENDOF
      some OF exit ENDOF
   ;MATCH
   s quoted key c SHARED-NEW {: t:^ :}
   [: [: t SHARED-ENTER ;] WITH-SHARED-LOCK ;] catch {: code:n :}
   code 0<> if t SHARED-FREE code throw then
   {: held:^ :}
   held t <> if t SHARED-FREE then
   held ;

\ Leaves the cell holding the text, its hold on the one before ended after.
: SLOT! ( str bool ^nullable<shared> ^call -- )
   {: s:str quoted:bool at:^ c :}
   s quoted c SHARED-TAKE {: t:^ :}
   at SLOT-GIVE
   t NULLABLE:SOME at ! ;

\ SLOT! of the text REQUIRE-SOME passes.
: SLOT-SOME ( str str bool ^nullable<shared> ^call -- )
   {: s:str ns:str quoted:bool at:^ c :}
   s ns REQUIRE-SOME
   s quoted at c SLOT! ;

\ No reply usage seen yet.
: RESET-USAGE ( ^call -- )
   TOKENS {: t :}
   false t TOKENS-SEEN !
   OPTION:NONE t TOKENS-INPUT !
   OPTION:NONE t TOKENS-CACHED !
   OPTION:NONE t TOKENS-WRITTEN !
   OPTION:NONE t TOKENS-WRITTEN-30M !
   OPTION:NONE t TOKENS-WRITTEN-12H !
   OPTION:NONE t TOKENS-OUTPUT !
   OPTION:NONE t TOKENS-REASONING !
   OPTION:NONE t TOKENS-SEARCHES ! ;

\ No reply has named what served it yet.
: CLEAR-SERVED-BY ( ^call -- )
   SERVED-BY {: s :}
   s SERVED-BY-TIER @ 0 VEC:RESIZE
   s SERVED-BY-MODEL @ 0 VEC:RESIZE
   OPTION:NONE s SERVED-BY-CREATED ! ;

\ A call reports only the counts of its own reply, a rejected one included.
: CLEAR-COUNTS ( ^call -- )
   {: c :}
   0 c MODEL-CALL:INPUT-TOKENS !
   0 c MODEL-CALL:CACHED-TOKENS !
   0 c MODEL-CALL:OUTPUT-TOKENS !
   0 c MODEL-CALL:REASONING-TOKENS !
   0 c MODEL-CALL:COUNTED !
   c RESET-USAGE ;

: OPEN-PREP ( ^call -- ^call )
   {: c :}
   SCRATCH-INITIAL OS-MEMORY:PAGE-SIZE max c SCRATCH-BASE-CELL !
   c INIT-BUFFERS
   TASK:NEW-SEMAPHORE c MODEL-CALL:GATE !
   true c MODEL-CALL:GATE-READY !
   1 c MODEL-CALL:GATE @ TASK:SEMAPHORE-INIT
   OPTION:NONE c MODEL-CALL:HANDLE !
   OPTION:NONE c MODEL-CALL:TRANSPORT !
   c IDLE!
   false c MODEL-CALL:CANCELLED !
   false c MODEL-CALL:STOPPED !
   OPENAI c MODEL-CALL:EMBEDDING-KIND !
   construct call-kind chat c MODEL-CALL:KIND !
   0 c MODEL-CALL:DIMS !
   0 c MODEL-CALL:DEADLINE !
   0 c MODEL-CALL:INPUT-COUNT !
   0 c MODEL-CALL:INPUT-U !
   0 c MODEL-CALL:RESPONSE-U !
   0 c MODEL-CALL:CONTENT-U !
   0 c MODEL-CALL:INCOMPLETE-U !
   0 c MODEL-CALL:PARTS-COUNT !
   construct input-state none c MODEL-CALL:CHAT-INPUT !
   construct reply-form none c MODEL-CALL:FORM !
   construct call-result none c MODEL-CALL:RESULT !
   false c MODEL-CALL:JOURNAL-READY !
   false c MODEL-CALL:TIER-RESEND !
   false c MODEL-CALL:PACE !
   false c MODEL-CALL:SYSTEM-CACHED !
   0 c MODEL-CALL:RESEND-WAIT !
   construct tier-step preferred c RECEIPT RECEIPT-TIER !
   NULLABLE:NONE c RECEIPT RECEIPT-CHARGE CHARGE-WINDOW !
   OPTION:NONE c MODEL-CALL:REPLAY-KIND !
   0 c PICK-CELL !
   0 c MAX-OUTPUT-CELL !
   0 c THRESHOLD-CELL !
   c CLEAR-COUNTS
   c ;

: RELEASE-OPEN ( ^call -- )
   {: c :}
   c MODEL-CALL:GATE-READY @ if
      c MODEL-CALL:GATE @ TASK:FREE-SEMAPHORE
      false c MODEL-CALL:GATE-READY !
   then
   c OPEN-BASE {: base:^ :}
   base DISPOSE-BUFFERS
   base ARENA-BYTES MEM:BYTES-ALLOC-LEN MEM:RELEASE-BYTES
   NULLABLE:NONE c MODEL-CALL:ARENA MODEL-ALLOCATION:BASE !
   0 c MODEL-CALL:ARENA MODEL-ALLOCATION:SIZE ! ;

: SCHEME-LEN ( str -- n )
   {: s:str :}
   s s" https://" STR:STARTS-WITH? if 8 exit then
   s s" http://" STR:STARTS-WITH? if 7 exit then
   0 ;

\ A base byte is printable and no userinfo, query or fragment delimiter, so
\ no credential rides in a URL that producer configs and journals record.
: BASE-BYTE? ( n -- bool )
   {: b:n :}
   b 32 > b 127 < and
   b [char] @ <> and b [char] ? <> and b [char] # <> and ;

\ The provider base every OpenAI-compatible route extends when none is set.
: OPENAI-BASE$ ( -- str ) s" https://api.openai.com/v1" ;

\ The configured base, or OpenAI's when none is set.
: BASE$ ( ^call -- str )
   BASE-URL$ {: base:str :}
   base STR:LEN 0= if OPENAI-BASE$ else base then ;

\ The base followed by the route; valid until the next rendering.
: URL$ ( str ^call -- str )
   {: route:str c :}
   c URL-BUF BUF:CLEAR
   c BASE$ {: base:str :}
   base c URL-BUF APPEND$
   route c URL-BUF APPEND$
   c URL-BUF BUFFER$ ;

: CHAT-URL$ ( ^call -- str )
   {: c :}
   s" /responses" c URL$ ;

: EMBED-URL$ ( ^call -- str )
   {: c :}
   s" /embeddings" c URL$ ;

: COUNT-URL$ ( ^call -- str )
   {: c :}
   s" /responses/input_tokens" c URL$ ;

: COMPACT-URL$ ( ^call -- str )
   {: c :}
   s" /responses/compact" c URL$ ;

: REQUEST-URL$ ( ^call -- str )
   {: c :}
   c MODEL-CALL:KIND @ MATCH call-kind
      chat OF c CHAT-URL$ ENDOF
      embed OF
         c MODEL-CALL:EMBEDDING-KIND @ OLLAMA =
         if c ENDPOINT$ else c EMBED-URL$ then
      ENDOF
      tally OF c COUNT-URL$ ENDOF
      compaction OF c COMPACT-URL$ ENDOF
   ;MATCH ;

: DIMS? ( n -- )
   {: dims:n :}
   dims 0 <= if
      s" an embedding dimension count of 1 or more"
      dims FMT:INT$
      s" pass the length of the model's vectors" CONFIG-REJECT
   then ;

: DIMS-DEADLINE! ( n n ^call -- )
   {: dims:n deadline:n c :}
   dims c MODEL-CALL:DIMS !
   deadline c MODEL-CALL:DEADLINE ! ;

public

: OPEN ( ^call -- )
   {: c :}
   c MODEL-CALL:ARENA MODEL-ALLOCATION:BASE @ MATCH nullable
      none OF ENDOF
      some OF drop E-STATE throw ENDOF
   ;MATCH
   ARENA-BYTES MEM:BYTES-ALLOC-LEN MEM:ALLOC-BYTES drop {: base:^ :}
   \ Fresh anonymous pages are zero; leave unused arena regions untouched.
   base NULLABLE:SOME c MODEL-CALL:ARENA MODEL-ALLOCATION:BASE !
   ARENA-BYTES c MODEL-CALL:ARENA MODEL-ALLOCATION:SIZE !
   false c MODEL-CALL:GATE-READY !
   c [: OPEN-PREP ;] catch {: code:n :} drop
   code 0<> if c RELEASE-OPEN code throw then ;


\ Installs the journal, which resumes completed calls from the caller's
\ durable store through get and put under the header's rules. OPEN disables it.
\ Each gets the request's journal input as its str, built for it: get's stands
\ until get answers false, else until the call's next request or CLOSE; put's
\ is the same bytes built again and stands until the next request or CLOSE.
: JOURNAL! ( n [ n str ^VEC:vector<u8> -- bool ] [ n str str -- ] ^call -- )
   {: ctx:n get put c :}
   c REQUIRE-REST
   ctx c MODEL-CALL:JOURNAL-CONTEXT !
   get c MODEL-CALL:JOURNAL-GET !
   put c MODEL-CALL:JOURNAL-PUT !
   true c MODEL-CALL:JOURNAL-READY ! ;

\ Installs the recorder, which records the call's sends through record and
\ each rejected reply through reject, under the header's rules.
: RECORDER! ( n [ n str -- n ] [ n n -- ] ^call -- )
   {: ctx:n record reject c :}
   c REQUIRE-REST
   c LEDGER {: l :}
   ctx l LEDGER-CONTEXT !
   record l LEDGER-RECORD !
   reject l LEDGER-REJECT !
   true l LEDGER-READY ! ;

\ What the next CHAT, START, COUNT-INPUT, COMPACT, EMBED, START-EMBED or REPLAY
\ is for: nonblank.
\ Each consumes it; with a recorder installed, one without a purpose is E-STATE.
\ An idle or prepared call is required, else E-STATE.
: PURPOSE? ( str -- bool )
   {: s:str :}
   s STR:LEN 0= if false exit then
   false s STR:LEN 0 ?do s STR:DATA i + c@ 32 > or loop ;

: PURPOSE! ( str ^call -- )
   {: s:str c :}
   c UNPREPARE drop
   s PURPOSE? 0= if
      s" a purpose with a byte other than a blank or a control" s
      s" name what the call is for" CONFIG-REJECT
   then
   s c PURPOSE-BUF REPLACE$
   s STR:LEN c LEDGER LEDGER-PENDING-U ! ;

\ The purpose of the call's request: the one PURPOSE! left pending, which a
\ request JOURNAL-INPUT$ finished carries, until a call takes it, then that
\ call's until the next PURPOSE!, so a journal get or put reads the purpose of
\ the request it receives. Empty when there is none. Valid until the next
\ PURPOSE! or CLOSE.
: PURPOSE$ ( ^call -- str )
   {: c :}
   c LEDGER LEDGER-PENDING-U @ 0<> if c PENDING$ exit then
   c LABEL$ ;

\ Text naming the work the call does, as the caller names it, copied into the
\ call and put into each of its failure lines; empty clears it. It changes no
\ request, journal input, cache key or record. An idle or prepared call is
\ required, else E-STATE.
: LOG-NOTE! ( str ^call -- )
   {: s:str c :}
   c REQUIRE-REST
   s c NOTE-BUF REPLACE$ ;

: BASE-URL? ( str -- bool )
   {: s:str :}
   s SCHEME-LEN {: scheme-u:n :}
   scheme-u 0= s STR:LEN scheme-u <= or if false exit then
   s STR:DATA s STR:LEN + 1- c@ [char] / = if false exit then
   true s STR:LEN 0 ?do s STR:DATA i + c@ BASE-BYTE? 0= if drop false then loop ;

\ The OpenAI-compatible base the chat, count, compaction and embedding routes
\ extend; empty restores OpenAI's.
: BASE-URL! ( str ^call -- )
   {: s:str c :}
   c UNPREPARE drop
   s STR:LEN 0<> if s BASE-URL? 0= if
      s" BASE-URL!'s http or https base with no trailing slash, userinfo, query or fragment"
      s
      s" pass the provider's base, as https://api.openai.com/v1, or an empty text for OpenAI's"
      URL-REJECT
   then then
   OPTION:NONE c MODEL-CALL:REPLAY-KIND !
   s STR:LEN 0= if c BASE-URL-BUF BUF:CLEAR exit then
   s c BASE-URL-BUF REPLACE$ ;

: GENERATION-MODEL! ( str ^call -- )
   {: s:str c :}
   c UNPREPARE drop
   s s" GENERATION-MODEL!'s model" c GEN-BUF REPLACE-SOME
   c FORGET-GEN-REPLAY ;

\ The reasoning effort of every chat and count without a purpose entry; empty
\ sends none.
: EFFORT! ( str ^call -- )
   {: s:str c :}
   c UNPREPARE drop
   s STR:LEN 0= if c EFFORT-BUF BUF:CLEAR
   else s s" EFFORT!'s effort" c EFFORT-BUF REPLACE-SOME then
   c FORGET-GEN-REPLAY ;

\ The provider's prompt cache key of every later generation call: requests
\ sharing a key share cache routing. Empty sends none. It leaves the reply,
\ so the journal input and replay, unchanged.
: CACHE-KEY! ( str ^call -- )
   {: s:str c :}
   c UNPREPARE drop
   s STR:LEN 0= if c CACHE-KEY-BUF BUF:CLEAR
   else s s" CACHE-KEY!'s key" c CACHE-KEY-BUF REPLACE-SOME then ;

\ The cache mode later chat requests name, empty none; explicit caches only to
\ marked parts. It leaves the reply, so the journal input and replay, alone.
: CACHE-MODE! ( str ^call -- )
   {: s:str c :}
   c UNPREPARE drop
   c CACHE-MODE-BYTES {: v:^ :}
   v 0 VEC:RESIZE
   s v VEC:APPEND ;

\ The most output tokens, reasoning included, of each later chat request alone,
\ 0 none; a chat's journal input names it, so a rejection replays only under it.
: MAX-OUTPUT! ( n ^call -- )
   {: n:n c :}
   c UNPREPARE drop
   n 0< if
      s" MAX-OUTPUT!'s count of 0 or more" n FMT:INT$
      s" pass the most output tokens, or 0 for no limit"
      CONFIG-REJECT
   then
   n c MAX-OUTPUT-CELL ! ;

\ The next CHAT, START or REPLAY is a warm, sent only to write the provider's
\ cache for the text its request starts with: a reply MAX-OUTPUT!'s limit
\ cuts, E-INCOMPLETE with the reason max_output_tokens, is its intended end.
\ Such a send is recorded and logged with the outcome warm, never failed, and
\ writes no failure line; the call still ends E-INCOMPLETE, as the reply it
\ asked for is cut. Any other ending is recorded as it would be. The next
\ call consumes it, as it does PURPOSE!'s purpose. It changes no request,
\ journal input or cache key. An idle or prepared call is required, else
\ E-STATE.
: WARM! ( ^call -- )
   {: c :}
   c REQUIRE-REST
   true c LEDGER LEDGER-WARM-PENDING ! ;

\ The input tokens past which each later chat request asks the provider to
\ compact its input before inference, a compaction item, which carries the
\ earlier context, then opening the reply's output; 0, OPEN's, asks for none.
\ A count, compaction or embedding request carries none. Any other below
\ 1000, the provider's least threshold, is E-CONFIG.
: COMPACT-AT! ( n ^call -- )
   {: n:n c :}
   c UNPREPARE drop
   n 0<> n 1000 < and if
      s" COMPACT-AT!'s count of 0, or of at least 1000, the provider's least"
      n FMT:INT$
      s" pass the input tokens to compact past, at least 1000, or 0 for none"
      CONFIG-REJECT
   then
   n c THRESHOLD-CELL ! ;

\ The service tier every generation request without a purpose entry names,
\ such as flex; empty sends none, so the provider serves its default.
\ Embedding requests carry none. The tier changes no content, so replay does
\ not depend on it.
: SERVICE-TIER! ( str ^call -- )
   {: s:str c :}
   c UNPREPARE drop
   s STR:LEN 0= if c TIER-BUF BUF:CLEAR
   else s s" SERVICE-TIER!'s tier" c TIER-BUF REPLACE-SOME then ;

\ Whether a call whose send fails E-TIER is sent again at once, once, with no
\ service tier, so the provider serves its default: each send is recorded,
\ the first tier_unavailable. A second E-TIER, a stopped call or a failed
\ recorder ends it. Another call's E-TIER changes no tier this call names.
: TIER-RESEND! ( bool ^call -- )
   {: on:bool c :}
   c REQUIRE-REST
   on c MODEL-CALL:TIER-RESEND ! ;

\ Whether the call's chat and embedding sends wait for room in their rate-limit
\ window, as last reported or throttled; none waits before its first report or
\ throttle.
: PACE! ( bool ^call -- )
   {: on:bool c :}
   c REQUIRE-REST
   on c MODEL-CALL:PACE ! ;

\ The most ms a send that ends in RESENDS?'s class rests before the same
\ request is sent again when its reply names no Retry-After: a random time
\ within the ms and within a second doubled with each resend. After a
\ Retry-After, at most 15 minutes of it, the rest adds that random time to
\ it. The resends have no cap: each send is recorded and its line names the
\ rest. A key the provider rejected or one its store refuses rests too, though
\ a person must act, and its line says so: the call then goes on by itself.
\ A spent quota (E-QUOTA) ends the call and later calls on that account
\ immediately until one due recovery probe. A key the provider does not know (coded
\ invalid_api_key, or a 401 with no code) is not sent again: after its rest
\ the call reads the store's item, 1 s apart, then doubling up to the ms, and
\ is sent again once that is another key or cannot be read.
\ Under a store that gives one value for the process's life (a systemd unit's
\ credentials under SECRET:DIR-BIND) such a call waits until the program
\ starts again.
\ A stop or CANCEL during it ends the call E-CANCELLED. 0, OPEN's, is off;
\ below 0 is E-CONFIG.
: RESEND-WAIT! ( n ^call -- )
   {: ms:n c :}
   c REQUIRE-REST
   ms 0< if
      s" RESEND-WAIT!'s ms of 0 or more" ms FMT:INT$
      s" pass the ms to rest before a resend, or 0 for none"
      CONFIG-REJECT
   then
   ms c MODEL-CALL:RESEND-WAIT ! ;

\ The generation model, effort and service tier of every later call for the
\ purpose, in place of the call's own; empty effort or tier sends none, even
\ when SERVICE-TIER! set one. A purpose takes one entry: a repeated purpose is
\ E-CONFIG.
: PURPOSE-MODEL! ( str str str str ^call -- )
   {: p:str m:str e:str t:str c :}
   c UNPREPARE drop
   p PURPOSE? 0= if
      s" PURPOSE-MODEL!'s purpose with a byte other than a blank or a control"
      p s" name what the purpose's calls are for" CONFIG-REJECT
   then
   m s" PURPOSE-MODEL!'s model" REQUIRE-SOME
   p c FIND-PURPOSE 0<> if
      s" a purpose with no entry yet" p
      s" give each purpose one PURPOSE-MODEL! entry" CONFIG-REJECT
   then
   p 0 c PURPOSE-TEXT+
   m 1 c PURPOSE-TEXT+
   e 2 c PURPOSE-TEXT+
   t 3 c PURPOSE-TEXT+
   c PURPOSE-NEW-AT PURPOSE-BYTES REGION SPAN:$ {: entry:str :}
   entry c PURPOSES-BUF APPEND$
   c FORGET-GEN-REPLAY ;

\ The effort a later chat for the purpose sends: its PURPOSE-MODEL! entry's when
\ it has one, else EFFORT!'s; empty when it sends none. The text lasts until
\ the call's purposes or effort change.
: PURPOSE-EFFORT$ ( str ^call -- str )
   {: p:str c :}
   p c FIND-PURPOSE {: r:n :}
   r 0<> if r 1- 2 c ENTRY$ exit then
   c EFFORT-BUF BUFFER$ ;

\ The embedding model, its dimensions and the deadline in milliseconds that
\ ends each embedding call, connect included. It clears the identity.
: EMBEDDING-MODEL! ( str n n ^call -- )
   {: s:str dims:n deadline:n c :}
   c REQUIRE-REST
   dims DIMS?
   s s" EMBEDDING-MODEL!'s model" c EMBED-BUF REPLACE-SOME
   s" " c IDENTITY-BUF REPLACE$
   dims deadline c DIMS-DEADLINE!
   construct call-kind embed c REPLAYED? if
      OPTION:NONE c MODEL-CALL:REPLAY-KIND !
   then
   OPENAI c MODEL-CALL:EMBEDDING-KIND ! ;

\ The vector space an OpenAI embedding's configuration and journal input name
\ in place of its base URL, set after EMBEDDING-MODEL!; empty names the URL.
: EMBEDDING-IDENTITY! ( str ^call -- )
   {: s:str c :}
   c REQUIRE-REST
   c EMBED-MODEL$ STR:LEN 0=
   c MODEL-CALL:EMBEDDING-KIND @ OPENAI <> or if E-STATE throw then
   s c IDENTITY-BUF REPLACE$
   construct call-kind embed c REPLAYED? if
      OPTION:NONE c MODEL-CALL:REPLAY-KIND !
   then ;

\ Names the native credential store's item, by service and account, holding
\ the API key: the only source of a key. Each CHAT, COUNT-INPUT, COMPACT and
\ EMBED reads it with SECRET:READ into the request header. An open call that is
\ idle or holds a finished request is required, else E-STATE; an empty service
\ or account is E-CONFIG. At CHAT, COUNT-INPUT, COMPACT and EMBED a missing,
\ empty or non-printable item is E-KEY, and SECRET:E-CONFIG, SECRET:E-ACCESS
\ and SECRET:E-UNAVAILABLE pass through; a call with no item named fails there
\ with E-CONFIG. The key spec holds the service, then the account from byte
\ key-split.
: API-KEY! ( str str ^call -- )
   {: svc:str acct:str c :}
   c REQUIRE-REST
   svc s" API-KEY!'s service" REQUIRE-SOME
   acct s" API-KEY!'s account" REQUIRE-SOME
   svc c KEY-SPEC-BUF REPLACE$
   acct c KEY-SPEC-BUF APPEND$
   svc STR:LEN c MODEL-CALL:KEY-SPLIT ! ;

: SYSTEM! ( str ^call -- )
   {: s:str c :}
   c UNPREPARE drop
   s s" SYSTEM!'s text" true c REQUEST REQUEST-SYSTEM c SLOT-SOME
   false c MODEL-CALL:SYSTEM-CACHED ! ;

\ SYSTEM!, sent as the input's first message, a developer one whose part
\ carries the breakpoint the instructions member cannot; journaled as SYSTEM!.
: CACHE-SYSTEM! ( str ^call -- )
   {: s:str c :}
   c UNPREPARE drop
   s s" CACHE-SYSTEM!'s text" true c REQUEST REQUEST-SYSTEM c SLOT-SOME
   true c MODEL-CALL:SYSTEM-CACHED ! ;

: SCHEMA! ( str ^call -- )
   {: s:str c :}
   c UNPREPARE drop
   s s" SCHEMA!'s schema" false c REQUEST REQUEST-FORM c SLOT-SOME
   construct reply-form schema c MODEL-CALL:FORM ! ;

\ Rejects WEB-SEARCH! on a call whose form, named by the text, is no schema.
: SEARCH-REJECT ( str -- )
   {: fs:str :}
   s" a schema set by SCHEMA!" fs
   s" pass the reply's JSON schema to SCHEMA! before WEB-SEARCH!" CONFIG-REJECT ;

\ The SCHEMA! call also offers the provider's hosted web search, which the
\ model may use before it answers, and asks for the URLs its searches consulted
\ (SOURCES). The next SCHEMA! or TOOLS! sets the form without it. A call with
\ no schema set is E-CONFIG.
: WEB-SEARCH! ( ^call -- )
   {: c :}
   c UNPREPARE drop
   c MODEL-CALL:FORM @ MATCH reply-form
      none OF s" " SEARCH-REJECT ENDOF
      schema OF ENDOF
      search OF ENDOF
      tools OF s" TOOLS!'s tools" SEARCH-REJECT ENDOF
      offered OF s" TOOLS!'s tools" SEARCH-REJECT ENDOF
   ;MATCH
   construct reply-form search c MODEL-CALL:FORM ! ;

\ The tools a call offers, a JSON array of OpenAI function tools checked when
\ the request is finished; the last of SCHEMA! and TOOLS! decides its form.
\ The model must call one of them. One that would rather end with a message
\ can then reason on until the provider cuts its reply, E-INCOMPLETE with the
\ reason max_messages; TOOL-OPTIONAL! lets it.
: TOOLS! ( str ^call -- )
   {: s:str c :}
   c UNPREPARE drop
   s s" TOOLS!'s tools" false c REQUEST REQUEST-FORM c SLOT-SOME
   construct reply-form tools c MODEL-CALL:FORM ! ;

private

\ Rejects TOOL-OPTIONAL! on a call whose form, named by the text, is no tools.
: OPTIONAL-REJECT ( str -- )
   {: fs:str :}
   s" tools set by TOOLS!" fs
   s" pass the call's tools to TOOLS! before TOOL-OPTIONAL!" CONFIG-REJECT ;

public

\ The TOOLS! call may be answered by a message in place of a tool call. Such
\ a reply is whole: its OUTPUT$ holds the message and no function call, and
\ its content is empty, as a tool call's is. The next SCHEMA! or TOOLS! sets
\ the form without it. A call with no tools set is E-CONFIG.
: TOOL-OPTIONAL! ( ^call -- )
   {: c :}
   c UNPREPARE drop
   c MODEL-CALL:FORM @ MATCH reply-form
      none OF s" " OPTIONAL-REJECT ENDOF
      schema OF s" SCHEMA!'s schema" OPTIONAL-REJECT ENDOF
      search OF s" SCHEMA!'s schema" OPTIONAL-REJECT ENDOF
      tools OF ENDOF
      offered OF ENDOF
   ;MATCH
   construct reply-form offered c MODEL-CALL:FORM ! ;

\ Model settings a host files in the native credential store under one
\ service of its choice, one generic-password item per fixed account:
\ "model" names the generation model (required), "base-url" an
\ OpenAI-compatible base BASE-URL! accepts (optional; absent or empty is
\ OpenAI's) and "api-key" holds the key API-KEY! names. A host keeps one in
\ zeroed storage (1 TYPED-BUFFER S MODEL:settings); SETTINGS-OPEN reads the
\ model and base once into bytes the settings own until SETTINGS-CLOSE.
STRUCTURE settings DERIVE addr
   FIELD bufs nullable<u8>
   FIELD ready n
;STRUCTURE

private

0 constant SETTING-SERVICE
1 constant SETTING-MODEL
2 constant SETTING-BASE
3 constant SETTING-BUFFERS

\ BUFS holds SETTING-BUFFERS cells, each a setting's vector once READY counts it.
: SETTING-CELL ( ^u8 n -- ^^VEC:vector<u8> ) cells + >VEC-CELL ;

: SETTING-BUF ( ^u8 n -- ^VEC:vector<u8> ) SETTING-CELL @ ;

: SETTING-ACCOUNT$ ( n -- str )
   case
      SETTING-MODEL of s" model" endof
      SETTING-BASE of s" base-url" endof
      E-STATE throw
   endcase ;

: SETTING$ ( ^u8 n -- str ) SETTING-BUF VEC:BYTES ;


\ Reads the item of setting idx into its vector and returns its length; a
\ missing item reads as empty.
: SETTING-READ ( ^u8 n -- n )
   {: bufs:^ idx:n :}
   bufs idx SETTING-BUF {: v:^ :}
   bufs SETTING-SERVICE SETTING$ idx SETTING-ACCOUNT$
   v SECRET:READ if v VEC:COUNT else 0 then ;


: SETTINGS-FILL ( str ^settings ^u8 -- str ^settings )
   {: svc:str s bufs:^ :}
   SETTING-BUFFERS 0 ?do
      HEAP:WIPING 0 [type] u8 VEC:NEW bufs i SETTING-CELL !
      i 1+ s MODEL-SETTINGS:READY !
   loop
   bufs SETTING-SERVICE SETTING-BUF {: sv:^ :}
   svc sv VEC:APPEND
   bufs SETTING-MODEL SETTING-READ 0= if
      s" a service whose model item names the generation model" svc
      s" file the model's name in the service's model item" CONFIG-REJECT
   then
   bufs SETTING-BASE SETTING-READ {: bu:n :}
   bu 0<> if bufs SETTING-BASE SETTING$ BASE-URL? 0= if
      s" a service whose base-url item holds a base BASE-URL! takes" svc
      s" file an http or https base with no trailing slash, userinfo, query or fragment in the service's base-url item, or erase the item"
      CONFIG-REJECT
   then then
   svc s ;


: SETTINGS-RELEASE ( ^settings ^u8 -- )
   {: s bufs:^ :}
   s MODEL-SETTINGS:READY @ 0 ?do bufs i SETTING-BUF VEC:DELETE loop
   bufs SETTING-BUFFERS cells MEM:BYTES-ALLOC-LEN MEM:RELEASE-BYTES
   NULLABLE:NONE s MODEL-SETTINGS:BUFS !
   0 s MODEL-SETTINGS:READY ! ;

: SETTINGS-OPEN? ( ^settings -- bool )
   MODEL-SETTINGS:BUFS @ MATCH nullable
      none OF false ENDOF
      some OF drop true ENDOF
   ;MATCH ;

\ The open settings' bufs; closed settings are E-STATE.
: OPEN-BUFS ( ^settings -- ^u8 )
   MODEL-SETTINGS:BUFS @ MATCH nullable
      none OF E-STATE throw ENDOF
      some OF ENDOF
   ;MATCH ;

public

\ Reads service's model and base-url items into the closed settings s.
\ An open s is E-STATE. An empty service, a missing or empty model item, or a
\ non-empty base-url item BASE-URL! rejects is E-CONFIG; SECRET:E-CONFIG,
\ SECRET:E-ACCESS and SECRET:E-UNAVAILABLE pass through. A failed open
\ leaves s closed.
: SETTINGS-OPEN ( str ^settings -- )
   {: svc:str s :}
   s SETTINGS-OPEN? if E-STATE throw then
   svc s" SETTINGS-OPEN's service" REQUIRE-SOME
   SETTING-BUFFERS cells MEM:BYTES-ALLOC-LEN MEM:ALLOC-BYTES drop
   {: bufs:^ :}
   bufs NULLABLE:SOME s MODEL-SETTINGS:BUFS !
   0 s MODEL-SETTINGS:READY !
   svc s [: bufs SETTINGS-FILL ;] catch {: code:n :}
   code REASON:TEXT$ {: t:str :}
   drop drop
   code 0<> if
      s bufs SETTINGS-RELEASE
      t STR:LEN 0<> if t code REASON:THROW then
      code throw
   then ;

\ Releases the settings' bytes; closed settings are E-STATE.
: SETTINGS-CLOSE ( ^settings -- )
   {: s :}
   s s OPEN-BUFS SETTINGS-RELEASE ;

\ The open settings' service, model and base URL (empty when its item is
\ absent or empty). The bytes stay owned by the settings until SETTINGS-CLOSE.
\ Closed settings are E-STATE.
: SETTINGS-SERVICE$ ( ^settings -- str ) OPEN-BUFS SETTING-SERVICE SETTING$ ;

: SETTINGS-MODEL$ ( ^settings -- str ) OPEN-BUFS SETTING-MODEL SETTING$ ;

: SETTINGS-BASE$ ( ^settings -- str ) OPEN-BUFS SETTING-BASE SETTING$ ;

\ Sets the call's generation model, base URL and the service's "api-key" item
\ as its key, copying each into the call: the settings may close after.
\ A busy or unopened call, or closed settings, is E-STATE.
: SETTINGS-APPLY ( ^settings ^call -- )
   {: s c :}
   c REQUIRE-REST
   s SETTINGS-MODEL$ c GENERATION-MODEL!
   s SETTINGS-BASE$ c BASE-URL!
   s SETTINGS-SERVICE$ s" api-key" c API-KEY! ;

private

: WRITER ( ^call -- ^JSON:writer ) MODEL-CALL:BODY-W ;

\ The flag says whether the configuration carries the effort, when one is set.
: BUILD-GEN-CONFIG ( bool ^call -- )
   {: shaped:bool c :}
   c WRITER c GEN-CONFIG-BYTES JSON:OPEN drop
   c WRITER JSON:WRITE-OBJECT-START
   s" backend" s" openai-responses" JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA
   s" model" c GEN$ JSON:WRITE-FIELD-S
   shaped c EFFORT$ STR:LEN 0<> and if
      JSON:WRITE-COMMA s" effort" c EFFORT$ JSON:WRITE-FIELD-S
   then
   JSON:WRITE-COMMA s" base_url" c BASE$ JSON:WRITE-FIELD-S
   JSON:WRITE-OBJECT-END drop
   c WRITER JSON:CLOSE ;

\ Whether EMBEDDING-IDENTITY! or OLLAMA! set an identity.
: IDENTITY? ( ^call -- bool ) IDENTITY$ STR:LEN 0<> ;

: IDENTITY-FIELD ( ^JSON:writer ^call -- ^JSON:writer )
   {: c :}
   JSON:WRITE-COMMA s" identity" c IDENTITY$ JSON:WRITE-FIELD-S ;

: BUILD-EMBED-CONFIG ( ^call -- )
   {: c :}
   c WRITER c EMBED-CONFIG-BYTES JSON:OPEN drop
   c WRITER JSON:WRITE-OBJECT-START
   s" backend" c MODEL-CALL:EMBEDDING-KIND @ OLLAMA = if
      s" ollama" else s" openai-embeddings" then JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA s" model" c EMBED-MODEL$ JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA s" dimensions" c MODEL-CALL:DIMS @ JSON:WRITE-FIELD-U
   c MODEL-CALL:EMBEDDING-KIND @ OLLAMA = if
      c IDENTITY-FIELD
      JSON:WRITE-COMMA s" truncate" false JSON:WRITE-FIELD-BOOL
   else
      c IDENTITY? if c IDENTITY-FIELD
      else JSON:WRITE-COMMA s" base_url" c BASE$ JSON:WRITE-FIELD-S then
   then
   JSON:WRITE-OBJECT-END drop
   c WRITER JSON:CLOSE ;

public

: GENERATION-CONFIG$ ( ^call -- str )
   {: c :}
   c REQUIRE-REST
   construct call-kind chat c REPLAYED? 0= if true c BUILD-GEN-CONFIG then
   c GEN-CONFIG$ ;

: EMBEDDING-CONFIG$ ( ^call -- str )
   {: c :}
   c REQUIRE-REST
   construct call-kind embed c REPLAYED? 0= if c BUILD-EMBED-CONFIG then
   c EMBED-CONFIG$ ;

\ Ollama's native /api/embed at endpoint. identity names the model artifact,
\ such as its manifest digest, and is the vector space's identity: a changed
\ artifact needs a new one even under the same tag, and the endpoint is a
\ producer input outside it. Requests send truncate:false because Ollama
\ truncates by default; a context overflow fails the call. dims and the
\ deadline in milliseconds are as EMBEDDING-MODEL! takes them.
: OLLAMA! ( str str str n n ^call -- )
   {: endpoint:str model:str identity:str dims:n deadline:n c :}
   c REQUIRE-REST
   dims DIMS?
   endpoint BASE-URL? 0= if
      s" OLLAMA!'s http or https endpoint with no trailing slash, userinfo, query or fragment"
      endpoint
      s" pass the Ollama server's embed URL, as http://localhost:11434/api/embed"
      URL-REJECT
   then
   model s" OLLAMA!'s model" REQUIRE-SOME
   identity s" OLLAMA!'s identity" REQUIRE-SOME
   endpoint c ENDPOINT-BUF REPLACE$
   model c EMBED-BUF REPLACE$
   identity c IDENTITY-BUF REPLACE$
   dims deadline c DIMS-DEADLINE!
   OLLAMA c MODEL-CALL:EMBEDDING-KIND !
   construct call-kind embed c REPLAYED? if
      OPTION:NONE c MODEL-CALL:REPLAY-KIND !
   then ;

private

\ Finishes a building input and passes a finished one, as a count or a
\ compaction leaves it.
: FINISH-INPUT ( ^call -- )
   {: c :}
   c MODEL-CALL:CHAT-INPUT @ MATCH input-state
      none OF E-STATE throw ENDOF
      building OF construct input-state finished c MODEL-CALL:CHAT-INPUT ! ENDOF
      broken OF E-STATE throw ENDOF
      finished OF ENDOF
   ;MATCH ;

: PART-ADDED ( ^call -- )
   {: c :}
   c MODEL-CALL:PARTS-COUNT @ 1+ c MODEL-CALL:PARTS-COUNT !
   construct input-state building c MODEL-CALL:CHAT-INPUT ! ;

\ Adds a part of the kind that holds no text yet.
: PART+ ( part-kind ^call -- ^part )
   {: k:part-kind c :}
   c REQUEST REQUEST-PARTS @ VEC:PUSH {: p :}
   k p PART-KIND !
   NULLABLE:NONE p PART-TEXT !
   NULLABLE:NONE p PART-MIME !
   NULLABLE:NONE p PART-NOTED !
   p ;

: DRAFT-OPEN ( ^call -- )
   {: c :}
   c DRAFT-BYTES c RESET-BYTES
   c REQUEST REQUEST-SPLICES @ 0 VEC:RESIZE
   c WRITER c DRAFT-BYTES JSON:OPEN drop ;

\ Writes the text, its base64 when coded, as a splice: the draft keeps its
\ place, and the text stays until the draft's pieces are used.
: SPLICE-AS ( ^JSON:writer str bool ^call -- ^JSON:writer )
   {: s:str coded:bool c :}
   s" " JSON:WRITE-RAW
   c REQUEST REQUEST-SPLICES @ VEC:PUSH {: p :}
   c DRAFT-BYTES VEC:COUNT p SPLICE-OFF !
   s p SPLICE-TEXT !
   coded p SPLICE-CODED ! ;

\ Splices the text, one JSON value or several joined by commas, as it is.
: SPLICE ( ^JSON:writer str ^call -- ^JSON:writer )
   {: c :} false c SPLICE-AS ;

: PIECE+ ( str bool ^request -- )
   {: s:str coded:bool q :}
   s q REQUEST-PIECES @ VEC:PUSH !
   coded q REQUEST-CODED @ VEC:PUSH ! ;

\ The bytes sent of the pieces.
: PIECES-LEN ( ^request -- n )
   {: q :}
   q REQUEST-PIECES @ q REQUEST-CODED @ TEXTS-LEN ;

\ Ends the draft and lists its pieces.
: DRAFT-DONE ( ^call -- )
   {: c :}
   c WRITER JSON:CLOSE
   c REQUEST {: q :}
   q REQUEST-SPLICES @ {: cuts:^ :}
   c DRAFT-BYTES VEC:BYTES {: own:str :}
   q REQUEST-PIECES @ 0 VEC:RESIZE
   q REQUEST-CODED @ 0 VEC:RESIZE
   0 cuts VEC:COUNT 0 ?do
      cuts i VEC:AT {: from:n p :}
      p SPLICE-OFF @ {: to:n :}
      own STR:DATA from + to from - >str false q PIECE+
      p SPLICE-TEXT @ p SPLICE-CODED @ q PIECE+
      to
   loop {: from:n :}
   own STR:DATA from + own STR:LEN from - >str false q PIECE+ ;

: BREAKPOINT-MEMBER ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-COMMA s" prompt_cache_breakpoint" JSON:WRITE-KEY
   JSON:WRITE-OBJECT-START
   s" mode" s" explicit" JSON:WRITE-FIELD-S
   JSON:WRITE-OBJECT-END ;

\ A text part of the quoted text.
: TEXT-PART ( ^JSON:writer str bool ^call -- ^JSON:writer )
   {: s:str bp:bool c :}
   JSON:WRITE-OBJECT-START
   s" type" s" input_text" JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA
   s" text" JSON:WRITE-KEY s c SPLICE
   bp if BREAKPOINT-MEMBER then
   JSON:WRITE-OBJECT-END ;

\ The media types IMAGE+ takes and base64 hold no byte JSON escapes.
: IMAGE-PART ( ^JSON:writer ^part ^call -- ^JSON:writer )
   {: p c :}
   JSON:WRITE-OBJECT-START
   s" type" s" input_image" JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA
   s" image_url" JSON:WRITE-KEY
   S\" \qdata:" JSON:WRITE-RAW p PART-MIME SLOT$ JSON:WRITE-RAW
   s" ;base64," JSON:WRITE-RAW
   p PART-TEXT SLOT$ true c SPLICE-AS
   S\" \q" JSON:WRITE-RAW
   JSON:WRITE-OBJECT-END ;

: SENT-PART ( ^JSON:writer ^part ^call -- ^JSON:writer )
   {: p c :}
   p PART-KIND @ MATCH part-kind
      plain OF p PART-TEXT SLOT$ false c TEXT-PART ENDOF
      cached OF p PART-TEXT SLOT$ true c TEXT-PART ENDOF
      image OF p c IMAGE-PART ENDOF
   ;MATCH ;

\ The part as the journal input names it: an image by its digest, a text with
\ no breakpoint.
: NOTED-PART ( ^JSON:writer ^part ^call -- ^JSON:writer )
   {: p c :}
   p PART-KIND @ MATCH part-kind
      plain OF p PART-TEXT SLOT$ false c TEXT-PART ENDOF
      cached OF p PART-TEXT SLOT$ false c TEXT-PART ENDOF
      image OF p PART-NOTED SLOT$ c SPLICE ENDOF
   ;MATCH ;

: EACH-PART ( ^JSON:writer ^call [ ^JSON:writer ^part ^call -- ^JSON:writer ] -- ^JSON:writer )
   {: c q :}
   c REQUEST REQUEST-PARTS @ {: v:^ :}
   JSON:WRITE-ARRAY-START
   v VEC:COUNT 0 ?do
      i 0 > if JSON:WRITE-COMMA then
      v i VEC:AT c q execute
   loop
   JSON:WRITE-ARRAY-END ;

\ Drops the input's parts and its items.
: EMPTY-INPUT ( ^call -- )
   {: c :}
   c REQUEST REQUEST-PARTS @ PARTS-GIVE
   c ITEMS-BUF c RESET-SCRATCH
   0 c MODEL-CALL:PARTS-COUNT ! ;

\ Adds a text part of the kind.
: ADD-TEXT ( str part-kind ^call -- )
   {: s:str k:part-kind c :}
   c UNPREPARE drop
   c REQUIRE-BUILDING
   construct input-state broken c MODEL-CALL:CHAT-INPUT !
   k c PART+ {: p :}
   s true p PART-TEXT c SLOT!
   c PART-ADDED ;

public

: PARTS-RESET ( ^call -- )
   {: c :}
   c UNPREPARE drop
   construct input-state broken c MODEL-CALL:CHAT-INPUT !
   0 c MODEL-CALL:HTTP-STATUS !
   c EMPTY-INPUT
   construct input-state building c MODEL-CALL:CHAT-INPUT ! ;

: TEXT+ ( str ^call -- )
   {: s:str c :}
   s construct part-kind plain c ADD-TEXT ;

\ TEXT+, the part asking the provider to cache the prompt up to its end. It
\ leaves the reply, so the journal input and replay, unchanged.
: CACHE-TEXT+ ( str ^call -- )
   {: s:str c :}
   s construct part-kind cached c ADD-TEXT ;

private

: IMAGE-MIME? ( str -- bool )
   {: s:str :}
   s s" image/png" STR:= if true exit then
   s s" image/jpeg" STR:= if true exit then
   s s" image/webp" STR:= if true exit then
   s s" image/gif" STR:= ;

\ The SHA-256 hex of the bytes the cell's text was given as, which its key
\ holds, valid until HASH-WORK's next use.
: IMAGE-DIGEST ( ^nullable<shared> ^call -- str )
   {: at:^ c :}
   c HASH-WORK SHA256-CTX-BYTES + 32 + {: hex:^ :}
   at @ MATCH nullable
      none OF E-STATE throw ENDOF
      some OF SHARED-KEY SPAN:$ STR:DATA hex SHA256>HEX ENDOF
   ;MATCH
   hex 64 >str ;

\ The image's object in the journal input, in the draft until its next use.
: IMAGE-NOTE$ ( str str ^call -- str )
   {: mime:str hex:str c :}
   c DRAFT-OPEN
   c WRITER JSON:WRITE-OBJECT-START
   s" type" s" image" JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA s" media_type" mime JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA s" sha256" hex JSON:WRITE-FIELD-S
   JSON:WRITE-OBJECT-END JSON:CLOSE
   c DRAFT-BYTES VEC:BYTES ;

public

\ An image's media type and its file's bytes, sent inline as base64. The journal
\ input holds their SHA-256, so a saved step stays small and the same image replays it.
: IMAGE+ ( str str ^call -- )
   {: mime:str data:str c :}
   c UNPREPARE drop
   c REQUIRE-BUILDING
   mime IMAGE-MIME? 0= if
      s" IMAGE+'s media type image/png, image/jpeg, image/webp or image/gif"
      mime s" pass one of those media types" CONFIG-REJECT
   then
   data STR:LEN 0= if
      s" IMAGE+'s image bytes" s" "
      s" pass the image file's bytes" CONFIG-REJECT
   then
   construct input-state broken c MODEL-CALL:CHAT-INPUT !
   construct part-kind image c PART+ {: p :}
   mime false p PART-MIME c SLOT!
   data false p PART-TEXT c SLOT!
   mime p PART-TEXT c IMAGE-DIGEST c IMAGE-NOTE$ false p PART-NOTED c SLOT!
   c PART-ADDED ;

private

: SETTING-THROW ( str str n -- )
   {: ns:str ts:str code:n :}
   code JSON:INPUT-FAULT? if ns ts NAMED-THROW then
   code 0<> if code throw then ;

: OBJECT-FIX$ ( -- str ) s" pass one JSON object" ;

: OBJECT-STEP ( str -- str )
   dup JSON:PARSE {: v :}
   v JSON:OBJECT? 0= if
      v s" an object" OBJECT-FIX$ JSON:REJECT
   then ;

\ Bytes that are not exactly one JSON object with unique member names are
\ E-CONFIG.
: CHECK-OBJECT ( str str -- )
   {: ns:str :}
   [: OBJECT-STEP ;] catch {: code:n :} drop
   code REASON:TEXT$ {: ts:str :}
   ns ts code SETTING-THROW ;

: TOOLS-FIX$ ( -- str ) s" pass one JSON array of one or more tool objects" ;

\ After the first element, `]` may also end the array.
: TOOL-EXPECTED$ ( n -- str )
   0= if s" an object" exit then
   s" an object or `]`" ;

: TOOL-STEP ( n JSON:value -- n )
   {: k:n v :}
   v JSON:OBJECT? 0= if
      v k TOOL-EXPECTED$ TOOLS-FIX$ JSON:REJECT
   then
   k 1+ ;

: TOOLS-STEP ( str -- str )
   dup JSON:PARSE {: v :}
   v JSON:ARRAY? 0= if v s" an array" TOOLS-FIX$ JSON:REJECT then
   0 v [: TOOL-STEP ;] JSON:EACH 0= if
      v s" a non-empty array" TOOLS-FIX$ JSON:REJECT
   then ;

\ Bytes that are not one non-empty JSON array of objects with unique member
\ names are E-CONFIG.
: CHECK-TOOLS ( str str -- )
   {: ns:str :}
   [: TOOLS-STEP ;] catch {: code:n :} drop
   code REASON:TEXT$ {: ts:str :}
   ns ts code SETTING-THROW ;

\ Appends an item's bytes to the items, after a single comma once there are
\ any.
: ITEM-JOIN ( str ^call -- )
   {: s:str c :}
   c ITEMS-BUF BUF:LEN@ BUF:BLEN>N 0<> if
      s" ," c ITEMS-BUF APPEND$
   then
   s c ITEMS-BUF APPEND$ ;

public

\ One OpenAI history item, E-CONFIG unless one JSON object with unique member
\ names; body and journal hold it verbatim after the parts' message, in order.
: ITEM+ ( str ^call -- )
   {: s:str c :}
   c UNPREPARE drop
   c REQUIRE-BUILDING
   s s" ITEM+'s item" CHECK-OBJECT
   construct input-state broken c MODEL-CALL:CHAT-INPUT !
   s c ITEM-JOIN
   construct input-state building c MODEL-CALL:CHAT-INPUT ! ;

private

\ A request's input: a model, instructions and at least one part or item, else
\ E-CONFIG.
: CHECK-INPUT ( ^call -- )
   {: c :}
   c GEN$ STR:LEN 0= if
      s" a generation model set by GENERATION-MODEL!" c GEN$
      s" pass the model's name to GENERATION-MODEL!" CONFIG-REJECT
   then
   c SYSTEM$ STR:LEN 0= if
      s" instructions set by SYSTEM!" c SYSTEM$
      s" pass the instructions to SYSTEM!" CONFIG-REJECT
   then
   c REQUEST REQUEST-PARTS @ VEC:COUNT 0= c ITEMS$ STR:LEN 0= and if
      s" at least one part or item" s" 0"
      s" add a part with TEXT+ or IMAGE+, or an item with ITEM+" CONFIG-REJECT
   then ;

: NO-FORM ( -- )
   s" a reply form set by SCHEMA! or TOOLS!" s" "
   s" pass the reply's JSON schema to SCHEMA! or its tools to TOOLS!"
   CONFIG-REJECT ;

: CHECK-CHAT ( ^call -- )
   {: c :}
   c CHECK-INPUT
   c MODEL-CALL:FORM @ MATCH reply-form
      none OF NO-FORM ENDOF
      schema OF c FORM$ s" SCHEMA!'s schema" CHECK-OBJECT ENDOF
      search OF c FORM$ s" SCHEMA!'s schema" CHECK-OBJECT ENDOF
      tools OF c FORM$ s" TOOLS!'s tools" CHECK-TOOLS ENDOF
      offered OF c FORM$ s" TOOLS!'s tools" CHECK-TOOLS ENDOF
   ;MATCH ;

: BODY-DONE ( ^call -- )
   {: c :}
   c DRAFT-DONE
   c REQUEST PIECES-LEN c REQUEST REQUEST-BODY-U ! ;

\ The members after a schema call's input: its strict JSON schema format.
: SCHEMA-TAIL ( ^JSON:writer ^call -- ^JSON:writer )
   {: c :}
   JSON:WRITE-COMMA
   s" text" JSON:WRITE-KEY
   JSON:WRITE-OBJECT-START
   s" format" JSON:WRITE-KEY
   JSON:WRITE-OBJECT-START
   s" type" s" json_schema" JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA
   s" name" s" answer" JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA
   s" strict" true JSON:WRITE-FIELD-BOOL
   JSON:WRITE-COMMA
   s" schema" JSON:WRITE-KEY c FORM$ c SPLICE
   JSON:WRITE-OBJECT-END
   JSON:WRITE-OBJECT-END ;

\ The tool choices: one of the tools must be called, or may be.
: REQUIRED$ ( -- str ) s" required" ;
: AUTO$ ( -- str ) s" auto" ;

: CHOICE-MEMBER ( ^JSON:writer str -- ^JSON:writer )
   {: choice:str :}
   JSON:WRITE-COMMA s" tool_choice" choice JSON:WRITE-FIELD-S ;

\ The members after a tools call's input: its tools, the choice, and no more
\ than one call.
: TOOL-MEMBERS ( ^JSON:writer str ^call -- ^JSON:writer )
   {: choice:str c :}
   JSON:WRITE-COMMA s" tools" JSON:WRITE-KEY c FORM$ c SPLICE
   choice CHOICE-MEMBER
   JSON:WRITE-COMMA s" parallel_tool_calls" false JSON:WRITE-FIELD-BOOL ;

\ TOOL-MEMBERS, and the reasoning items a later turn sends back asked for.
: TOOL-TAIL ( ^JSON:writer str ^call -- ^JSON:writer )
   TOOL-MEMBERS
   JSON:WRITE-COMMA s" include" JSON:WRITE-KEY
   JSON:WRITE-ARRAY-START
   s" reasoning.encrypted_content" JSON:WRITE-STRING
   JSON:WRITE-ARRAY-END ;

\ The provider's hosted web search as the call's one tool.
: SEARCH-TOOL ( ^JSON:writer -- ^JSON:writer )
   JSON:WRITE-COMMA s" tools" JSON:WRITE-KEY
   JSON:WRITE-ARRAY-START
   JSON:WRITE-OBJECT-START
   s" type" s" web_search" JSON:WRITE-FIELD-S
   JSON:WRITE-OBJECT-END
   JSON:WRITE-ARRAY-END ;

\ The web search tool, and the sources of its searches asked for in the reply.
: SEARCH-MEMBERS ( ^JSON:writer -- ^JSON:writer )
   SEARCH-TOOL
   JSON:WRITE-COMMA s" include" JSON:WRITE-KEY
   JSON:WRITE-ARRAY-START
   s" web_search_call.action.sources" JSON:WRITE-STRING
   JSON:WRITE-ARRAY-END ;

\ The effort member, when the call sends one.
: EFFORT-MEMBER ( ^JSON:writer ^call -- ^JSON:writer )
   {: c :}
   c EFFORT$ STR:LEN 0<> if
      JSON:WRITE-COMMA s" reasoning" JSON:WRITE-KEY
      JSON:WRITE-OBJECT-START
      s" effort" c EFFORT$ JSON:WRITE-FIELD-S
      JSON:WRITE-OBJECT-END
   then ;

\ The prompt cache key and the service tier, each when the call sets one.
: SERVICE-MEMBERS ( ^JSON:writer ^call -- ^JSON:writer )
   {: c :}
   c CACHE-KEY$ STR:LEN 0<> if
      JSON:WRITE-COMMA s" prompt_cache_key" c CACHE-KEY$ JSON:WRITE-FIELD-S
   then
   c TIER$ STR:LEN 0<> if
      JSON:WRITE-COMMA s" service_tier" c TIER$ JSON:WRITE-FIELD-S
   then ;

\ The prompt cache mode, when the call sets one.
: CACHE-MODE-MEMBER ( ^JSON:writer ^call -- ^JSON:writer )
   {: c :}
   c CACHE-MODE$ STR:LEN 0<> if
      JSON:WRITE-COMMA s" prompt_cache_options" JSON:WRITE-KEY
      JSON:WRITE-OBJECT-START
      s" mode" c CACHE-MODE$ JSON:WRITE-FIELD-S
      JSON:WRITE-OBJECT-END
   then ;

\ The output limit member, when the call sets one.
: OUTPUT-MEMBER ( ^JSON:writer ^call -- ^JSON:writer )
   {: c :}
   c MAX-OUTPUT-CELL @ 0 > if
      JSON:WRITE-COMMA s" max_output_tokens" c MAX-OUTPUT-CELL @ JSON:WRITE-FIELD-U
   then ;

\ The compaction member, when the call sets a threshold.
: COMPACTION-MEMBER ( ^JSON:writer ^call -- ^JSON:writer )
   {: c :}
   c THRESHOLD-CELL @ 0 > if
      JSON:WRITE-COMMA s" context_management" JSON:WRITE-KEY
      JSON:WRITE-ARRAY-START JSON:WRITE-OBJECT-START
      s" type" s" compaction" JSON:WRITE-FIELD-S
      JSON:WRITE-COMMA
      s" compact_threshold" c THRESHOLD-CELL @ JSON:WRITE-FIELD-U
      JSON:WRITE-OBJECT-END JSON:WRITE-ARRAY-END
   then ;

\ The instructions marked by CACHE-SYSTEM! as a developer message whose one
\ part carries the breakpoint.
: DEVELOPER-MESSAGE ( ^JSON:writer ^call -- ^JSON:writer )
   {: c :}
   JSON:WRITE-OBJECT-START
   s" role" s" developer" JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA s" content" JSON:WRITE-KEY
   JSON:WRITE-ARRAY-START
   c SYSTEM$ true c TEXT-PART
   JSON:WRITE-ARRAY-END
   JSON:WRITE-OBJECT-END ;

\ The instructions and the input: the parts' message, then the items. Marked
\ instructions go first in the input instead.
: INPUT-MEMBERS ( ^JSON:writer ^call -- ^JSON:writer )
   {: c :}
   c MODEL-CALL:SYSTEM-CACHED @ {: marked:bool :}
   marked 0= if
      JSON:WRITE-COMMA s" instructions" JSON:WRITE-KEY c SYSTEM$ c SPLICE
   then
   JSON:WRITE-COMMA
   s" input" JSON:WRITE-KEY
   JSON:WRITE-ARRAY-START
   marked if c DEVELOPER-MESSAGE then
   c REQUEST REQUEST-PARTS @ VEC:COUNT 0 > {: head:bool :}
   head if
      marked if JSON:WRITE-COMMA then
      JSON:WRITE-OBJECT-START
      s" role" s" user" JSON:WRITE-FIELD-S
      JSON:WRITE-COMMA
      s" content" JSON:WRITE-KEY c ['] SENT-PART EACH-PART
      JSON:WRITE-OBJECT-END
   then
   c ITEMS$ STR:LEN 0<> if
      head marked or if JSON:WRITE-COMMA then
      c ITEMS$ c SPLICE
   then
   JSON:WRITE-ARRAY-END ;

: CHAT-BODY ( ^call -- )
   {: c :}
   c DRAFT-OPEN
   c WRITER
   JSON:WRITE-OBJECT-START
   s" model" c GEN$ JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA s" store" false JSON:WRITE-FIELD-BOOL
   JSON:WRITE-COMMA s" stream" true JSON:WRITE-FIELD-BOOL
   c EFFORT-MEMBER
   c SERVICE-MEMBERS
   c CACHE-MODE-MEMBER
   c OUTPUT-MEMBER
   c COMPACTION-MEMBER
   c INPUT-MEMBERS
   c MODEL-CALL:FORM @ MATCH reply-form
      none OF NO-FORM ENDOF
      schema OF c SCHEMA-TAIL ENDOF
      search OF c SCHEMA-TAIL SEARCH-MEMBERS ENDOF
      tools OF REQUIRED$ c TOOL-TAIL ENDOF
      offered OF AUTO$ c TOOL-TAIL ENDOF
   ;MATCH
   JSON:WRITE-OBJECT-END drop
   c BODY-DONE ;

\ A count's body: the chat body's members the count endpoint takes, without
\ store, stream, include, prompt_cache_key, prompt_cache_options, service_tier,
\ max_output_tokens or context_management; a search call's tool is counted
\ with its schema.
: COUNT-BODY ( ^call -- )
   {: c :}
   c DRAFT-OPEN
   c WRITER
   JSON:WRITE-OBJECT-START
   s" model" c GEN$ JSON:WRITE-FIELD-S
   c EFFORT-MEMBER
   c INPUT-MEMBERS
   c MODEL-CALL:FORM @ MATCH reply-form
      none OF NO-FORM ENDOF
      schema OF c SCHEMA-TAIL ENDOF
      search OF c SCHEMA-TAIL SEARCH-TOOL ENDOF
      tools OF REQUIRED$ c TOOL-MEMBERS ENDOF
      offered OF AUTO$ c TOOL-MEMBERS ENDOF
   ;MATCH
   JSON:WRITE-OBJECT-END drop
   c BODY-DONE ;

\ The compact endpoint rejects tools, reasoning, text, store, stream and
\ include.
: COMPACT-BODY ( ^call -- )
   {: c :}
   c DRAFT-OPEN
   c WRITER
   JSON:WRITE-OBJECT-START
   s" model" c GEN$ JSON:WRITE-FIELD-S
   c SERVICE-MEMBERS
   c INPUT-MEMBERS
   JSON:WRITE-OBJECT-END drop
   c BODY-DONE ;

: INPUT$ ( n ^call -- str )
   {: idx:n c :}
   c INPUT-BUF BUF:SPAN
   c idx INPUT-OFF @ c idx INPUT-LEN @ SPAN:SUB SPAN:$ ;

: CHECK-EMBED ( ^call -- )
   {: c :}
   c EMBED-MODEL$ STR:LEN 0= if
      s" an embedding model set by EMBEDDING-MODEL! or OLLAMA!" c EMBED-MODEL$
      s" pass the model's name to EMBEDDING-MODEL! or OLLAMA!" CONFIG-REJECT
   then
   c MODEL-CALL:DIMS @ 0= if
      s" EMBEDDING-MODEL!'s or OLLAMA!'s dimensions of 1 or more"
      c MODEL-CALL:DIMS @ FMT:INT$
      s" pass the model's dimensions to EMBEDDING-MODEL! or OLLAMA!" CONFIG-REJECT
   then
   c MODEL-CALL:INPUT-COUNT @ 0= if
      s" at least one input" c MODEL-CALL:INPUT-COUNT @ FMT:INT$
      s" add each text to embed with INPUT+" CONFIG-REJECT
   then
   c MODEL-CALL:EMBEDDING-KIND @ OPENAI =
   c MODEL-CALL:INPUT-COUNT @ INPUT-MAX > and if E-CAPACITY throw then ;

: EMBED-BODY ( ^call -- )
   {: c :}
   c DRAFT-OPEN
   c WRITER
   JSON:WRITE-OBJECT-START
   s" model" c EMBED-MODEL$ JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA
   s" dimensions" c MODEL-CALL:DIMS @ JSON:WRITE-FIELD-U
   c MODEL-CALL:EMBEDDING-KIND @ OLLAMA = if
      JSON:WRITE-COMMA
      s" truncate" false JSON:WRITE-FIELD-BOOL
   else
      JSON:WRITE-COMMA
      s" encoding_format" s" base64" JSON:WRITE-FIELD-S
   then
   JSON:WRITE-COMMA
   s" input" JSON:WRITE-KEY
   JSON:WRITE-ARRAY-START
   c MODEL-CALL:INPUT-COUNT @ 0 ?do
      i 0 > if JSON:WRITE-COMMA then
      i c INPUT$ JSON:WRITE-STRING
   loop
   JSON:WRITE-ARRAY-END
   JSON:WRITE-OBJECT-END drop
   c BODY-DONE ;

\ A change to the inputs drops the vectors they gave; a chat's content stays.
: DROP-VECTORS ( ^call -- )
   {: c :}
   c MODEL-CALL:RESULT @ MATCH call-result
      none OF ENDOF
      content OF ENDOF
      vectors OF construct call-result none c MODEL-CALL:RESULT ! ENDOF
   ;MATCH ;

public

: INPUT-RESET ( ^call -- )
   {: c :}
   c REQUIRE-REST
   0 c MODEL-CALL:HTTP-STATUS !
   c INPUT-BUF BUF:CLEAR
   0 c MODEL-CALL:INPUT-U !
   0 c MODEL-CALL:INPUT-COUNT !
   c DROP-VECTORS ;

: INPUT+ ( str ^call -- )
   {: s:str c :}
   c REQUIRE-REST
   s s" INPUT+'s input" REQUIRE-SOME
   c PLACES c MODEL-CALL:INPUT-COUNT @ 1+ VEC:ENSURE-N
   c MODEL-CALL:INPUT-U @ c c MODEL-CALL:INPUT-COUNT @ INPUT-OFF !
   s STR:LEN c c MODEL-CALL:INPUT-COUNT @ INPUT-LEN !
   s c INPUT-BUF APPEND$
   c MODEL-CALL:INPUT-U @ s STR:LEN + c MODEL-CALL:INPUT-U !
   c MODEL-CALL:INPUT-COUNT @ 1+ c MODEL-CALL:INPUT-COUNT !
   c DROP-VECTORS ;

private

\ The member that carries the form's text in a chat's journal input.
: FORM-KEY$ ( ^call -- str )
   MODEL-CALL:FORM @ MATCH reply-form
      none OF NO-FORM ENDOF
      schema OF s" schema" ENDOF
      search OF s" schema" ENDOF
      tools OF s" tools" ENDOF
      offered OF s" tools" ENDOF
   ;MATCH ;

\ Whether the call's reply follows the provider's web searches.
: SEARCHED? ( ^call -- bool )
   MODEL-CALL:FORM @ MATCH reply-form
      none OF false ENDOF
      schema OF false ENDOF
      search OF true ENDOF
      tools OF false ENDOF
      offered OF false ENDOF
   ;MATCH ;

\ Whether the call's reply may be a message in place of a tool call.
: OPTIONAL? ( ^call -- bool )
   MODEL-CALL:FORM @ MATCH reply-form
      none OF false ENDOF
      schema OF false ENDOF
      search OF false ENDOF
      tools OF false ENDOF
      offered OF true ENDOF
   ;MATCH ;

\ A generation kind's journal kind and its endpoint; an embedding's is
\ JOURNAL-EMBED-INPUT.
: GEN-INPUT-KIND ( call-kind ^call -- str str )
   {: k:call-kind c :}
   k MATCH call-kind
      chat OF s" generation" c CHAT-URL$ ENDOF
      embed OF E-STATE throw ENDOF
      tally OF s" input_tokens" c COUNT-URL$ ENDOF
      compaction OF s" compaction" c COMPACT-URL$ ENDOF
   ;MATCH ;

\ Ends the draft of a journal input and keeps it whole, in a mapping of its own
\ that goes back to the system when it is dropped. No piece of it is coded.
: JOURNAL-DONE ( ^call -- )
   {: c :}
   c DRAFT-DONE
   c REQUEST REQUEST-PIECES @ {: v:^ :}
   c REQUEST PIECES-LEN {: len:n :}
   len MEM:BYTES-ALLOC-LEN MEM:ALLOC-BYTES drop {: to:^ :}
   to v VEC:COUNT 0 ?do v i VEC:AT @ PUT$ loop drop
   c REQUEST REQUEST-JOURNAL {: a :}
   to NULLABLE:SOME a MODEL-ALLOCATION:BASE !
   len a MODEL-ALLOCATION:SIZE ! ;

: JOURNAL-OPEN ( ^call -- )
   {: c :}
   c REQUEST JOURNAL-DROP
   c DRAFT-OPEN ;

\ A generation call's journal input for the kind.
: JOURNAL-GEN-INPUT ( call-kind ^call -- )
   {: k:call-kind c :}
   k c GEN-INPUT-KIND {: kind:str url:str :}
   k SHAPED? {: shaped:bool :}
   c JOURNAL-OPEN
   c WRITER JSON:WRITE-OBJECT-START
   s" kind" kind JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA s" configuration" JSON:WRITE-KEY
   JSON:WRITE-OBJECT-START
   s" backend" s" openai-responses" JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA s" model" c GEN$ JSON:WRITE-FIELD-S
   shaped c EFFORT$ STR:LEN 0<> and if
      JSON:WRITE-COMMA s" effort" c EFFORT$ JSON:WRITE-FIELD-S
   then
   k LIMITED? if c OUTPUT-MEMBER c COMPACTION-MEMBER then
   JSON:WRITE-COMMA s" endpoint" url JSON:WRITE-FIELD-S
   JSON:WRITE-OBJECT-END
   JSON:WRITE-COMMA s" instructions" JSON:WRITE-KEY c SYSTEM$ c SPLICE
   shaped if JSON:WRITE-COMMA c FORM-KEY$ JSON:WRITE-KEY c FORM$ c SPLICE then
   shaped c SEARCHED? and if
      JSON:WRITE-COMMA s" web_search" true JSON:WRITE-FIELD-BOOL
   then
   shaped c OPTIONAL? and if AUTO$ CHOICE-MEMBER then
   JSON:WRITE-COMMA s" parts" JSON:WRITE-KEY c ['] NOTED-PART EACH-PART
   c ITEMS$ STR:LEN 0<> if
      JSON:WRITE-COMMA s" items" JSON:WRITE-KEY
      JSON:WRITE-ARRAY-START c ITEMS$ c SPLICE JSON:WRITE-ARRAY-END
   then
   JSON:WRITE-OBJECT-END drop
   c JOURNAL-DONE ;

: JOURNAL-EMBED-INPUT ( ^call -- )
   {: c :}
   c JOURNAL-OPEN
   c WRITER JSON:WRITE-OBJECT-START
   s" kind" s" embedding" JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA s" configuration" JSON:WRITE-KEY
   JSON:WRITE-OBJECT-START
   s" backend" c MODEL-CALL:EMBEDDING-KIND @ OLLAMA = if
      s" ollama" else s" openai-embeddings" then JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA s" model" c EMBED-MODEL$ JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA s" dimensions" c MODEL-CALL:DIMS @ JSON:WRITE-FIELD-U
   c MODEL-CALL:EMBEDDING-KIND @ OLLAMA = if
      c IDENTITY-FIELD
      JSON:WRITE-COMMA s" truncate" false JSON:WRITE-FIELD-BOOL
      JSON:WRITE-COMMA s" endpoint" c ENDPOINT$ JSON:WRITE-FIELD-S
   else
      c IDENTITY? if c IDENTITY-FIELD then
      JSON:WRITE-COMMA s" endpoint" c EMBED-URL$ JSON:WRITE-FIELD-S
   then
   JSON:WRITE-OBJECT-END
   JSON:WRITE-COMMA s" input" JSON:WRITE-KEY
   JSON:WRITE-ARRAY-START
   c MODEL-CALL:INPUT-COUNT @ 0 ?do
      i 0 > if JSON:WRITE-COMMA then
      i c INPUT$ JSON:WRITE-STRING
   loop
   JSON:WRITE-ARRAY-END
   JSON:WRITE-OBJECT-END drop
   c JOURNAL-DONE ;

\ Builds the last call's journal input unless its request holds it: a get that
\ answered false dropped it.
: JOURNAL-HOLD ( ^call -- )
   {: c :}
   c JOURNAL-INPUT-SPAN$ STR:LEN 0<> if exit then
   c MODEL-CALL:KIND @ {: k:call-kind :}
   k GENERATES? if k c JOURNAL-GEN-INPUT else c JOURNAL-EMBED-INPUT then ;

: TRANSPORT-FAILED ( CURL:code ^call -- )
   LEDGER {: code:CURL:code l :}
   code CURL:CODE>N l LEDGER-TRANSPORT !
   E-TRANSPORT throw ;

: CHECK-STATUS ( CURL:status ^call -- )
   {: s:CURL:status c :}
   s MATCH CURL:status
      ok OF ENDOF
      failed OF c TRANSPORT-FAILED ENDOF
   ;MATCH ;

: OPEN-HANDLE ( ^call -- CURL:handle )
   {: c :}
   CURL:INIT
   MATCH CURL:init-result
      ready OF ENDOF
      failed OF c TRANSPORT-FAILED ENDOF
   ;MATCH ;

: HEADER-WIPE ( ^call -- ) KEY-LINE-BUF 0 VEC:RESIZE ;

: KEY-PREFIX$ ( -- str ) s" Authorization: Bearer " ;

: KEY-FAULT! ( key-fault ^call -- ) RECEIPT RECEIPT-KEY-READ ! ;

\ Keeps how the key read failed and throws E-KEY.
: KEY-REJECT ( key-fault ^call -- ) KEY-FAULT! E-KEY throw ;

\ A key is one or more bytes from ! to ~.
: KEY-CHECK ( str ^call -- )
   {: s:str c :}
   s STR:LEN 0= if construct key-fault empty c KEY-REJECT then
   s STR:LEN 0 ?do
      s STR:DATA i + c@ {: b:n :}
      b 33 < b 126 > or if
         construct key-fault unprintable c KEY-REJECT
      then
   loop ;


\ Fills the header line with its prefix and the store's item; false when the
\ item is missing.
: KEY-LOAD ( ^call -- bool )
   {: c :}
   c KEY-LINE-BUF {: line:^ :}
   KEY-PREFIX$ line VEC:APPEND
   c KEY-SPEC$ {: spec:str :}
   c MODEL-CALL:KEY-SPLIT @ {: su:n :}
   spec STR:DATA su >str spec STR:DATA su + spec STR:LEN su - >str
   line SECRET:READ ;

\ The key in the header line KEY-LOAD filled.
: LINE-KEY$ ( ^call -- str )
   KEY-LINE-BUF VEC:SPAN KEY-PREFIX$ STR:LEN SPAN:SKIP SPAN:$ ;

\ Keeps the digest of the header line's key and zeroes the hash's work area,
\ which holds the key's bytes after it.
: KEY-DIGEST ( ^call -- )
   {: c :}
   [: c HASH-WORK c LINE-KEY$
      c RECEIPT RECEIPT-KEY-DIGEST SPAN:$ STR:DATA SHA256-IN ;]
   [: 0 c HASH-SPAN SPAN:FILL ;] finally ;

\ Whether the key last read is the one the provider refused the call.
: READ-REFUSED? ( ^call -- bool )
   RECEIPT {: r :}
   r RECEIPT-REFUSED @ 0= if false exit then
   r RECEIPT-KEY-DIGEST SPAN:$ r RECEIPT-REFUSED-DIGEST SPAN:$ STR:= ;

\ Keeps the key last read as the one the provider refused the call.
: KEEP-REFUSED ( ^call -- )
   RECEIPT {: r :}
   r RECEIPT-KEY-DIGEST SPAN:$ r RECEIPT-REFUSED-DIGEST SPAN:COPY
   true r RECEIPT-REFUSED ! ;

\ Throws what the read of the look that led to this send threw, once.
: LOOK-THROW ( ^call -- )
   RECEIPT RECEIPT-LOOK-FAULT {: at:^ :}
   at @ {: code:n :}
   0 at !
   code 0<> if code throw then ;

\ Reads the store's item into the header line; a missing, empty or
\ non-printable item is E-KEY.
: KEY-READ ( ^call -- )
   {: c :}
   c LOOK-THROW
   c KEY-LOAD 0= if construct key-fault missing c KEY-REJECT then
   c LINE-KEY$ c KEY-CHECK ;


\ How the store's rejection failed the key read; none for another fault.
: STORE-FAULT ( n -- key-fault )
   {: code:n :}
   code SECRET:E-ACCESS = if construct key-fault denied exit then
   code SECRET:E-UNAVAILABLE = if construct key-fault unavailable exit then
   code SECRET:E-CONFIG = if construct key-fault config exit then
   construct key-fault none ;


\ The store's own failures pass through, kept as how the key read failed.
: KEY-FETCH ( ^call -- )
   {: c :}
   [: c KEY-READ ;] catch {: fault:n :}
   fault 0= if exit then
   fault E-KEY <> if fault STORE-FAULT c KEY-FAULT! then
   fault throw ;


\ The header line of a send. The last key the provider refused the call fails
\ here as it did there, so it leaves in no request: a store may answer a
\ rest's look and the send that follows it differently.
: KEY-LINE ( ^call -- str )
   {: c :}
   c KEY-SPEC$ {: spec:str :}
   spec STR:LEN 0= if
      s" an API key item named by API-KEY!" spec
      s" pass API-KEY! the service and account of the store item holding the key"
      CONFIG-REJECT
   then
   c KEY-FETCH
   c KEY-DIGEST
   c READ-REFUSED? if construct key-fault wrong c KEY-REJECT then
   c KEY-LINE-BUF VEC:BYTES ;

: KEY-HEADER-KEEP ( CURL:handle ^call -- CURL:handle ^call )
   2dup KEY-LINE CURL:HEADER+ over CHECK-STATUS ;

\ Whether the call's request carries the API key: all but an Ollama embed.
: KEYED? ( ^call -- bool )
   {: c :}
   c MODEL-CALL:KIND @ MATCH call-kind
      chat OF true ENDOF
      embed OF c MODEL-CALL:EMBEDDING-KIND @ OLLAMA <> ENDOF
      tally OF true ENDOF
      compaction OF true ENDOF
   ;MATCH ;

: SET-HEADERS ( CURL:handle ^call -- )
   {: h:CURL:handle c :}
   h s" Content-Type: application/json" CURL:HEADER+ c CHECK-STATUS
   c KEYED? if
      h c [: KEY-HEADER-KEEP ;] catch {: fault:n :} 2drop
      c HEADER-WIPE  fault 0<> if fault throw then
   then ;

\ Starts an exchange as the call's transport, which CANCEL ends. A stopped
\ call starts none, so no request leaves after REQUEST-LAST.
: START-LOCKED ( ^call -- ^call )
   {: c :}
   c MODEL-CALL:STOPPED @ c MODEL-CALL:CANCELLED @ or if
      E-CANCELLED throw
   then
   c MODEL-CALL:TRANSPORT @ MATCH option
      none OF ENDOF
      some OF drop E-STATE throw ENDOF
   ;MATCH
   c MODEL-CALL:HANDLE @ MATCH option
      none OF E-STATE throw ENDOF
      some OF {: h:CURL:handle :}
         TIME:MONO-NS EPOCH-MS {: started:n at:n :}
         h CURL:STREAM-START c CHECK-STATUS
         h OPTION:SOME c MODEL-CALL:TRANSPORT !
         c LEDGER LEDGER-DISPATCHED @ 0= if started at c DISPATCHED then
      ENDOF
   ;MATCH
   c ;

: START-TRANSFER ( ^call -- )
   {: c :}
   c MODEL-CALL:GATE @ TASK:WAIT-SEM
   [: c START-LOCKED drop ;]
   [: c MODEL-CALL:GATE @ TASK:SIGNAL-SEM ;] finally ;

\ Clears the call's transfer, keeping in the receipt whether a CANCEL cut it:
\ CANCEL-LOCKED clears the transfer it cuts.
: END-TRANSFER ( ^call -- )
   {: c :}
   c MODEL-CALL:GATE @ TASK:WAIT-SEM
   [: c MODEL-CALL:TRANSPORT @ MATCH option
         none OF true ENDOF
         some OF drop false ENDOF
      ;MATCH c RECEIPT RECEIPT-CUT !
      OPTION:NONE c MODEL-CALL:TRANSPORT ! ;]
   [: c MODEL-CALL:GATE @ TASK:SIGNAL-SEM ;] finally ;

\ Ollama's error text for an input longer than the model's context.
: OLLAMA-SIZE? ( str -- bool )
   {: s:str :}
   s s" exceeds the context length" STR:CONTAINS?
   s s" exceeds maximum context length" STR:CONTAINS? or ;

\ OpenAI's error codes for a request past the model's size.
: SIZE-CODE? ( JSON:value -- bool )
   {: v :}
   v s" context_length_exceeded" JSON:STRING=
   v s" string_above_max_length" JSON:STRING= or ;

\ OpenAI's messages for an embeddings input past the model's size, sent with a
\ null code: its earlier wording, which starts the message, and its current
\ one, which follows the input's name.
: SIZE-TEXT? ( str -- bool )
   {: s:str :}
   s s" This model's maximum context length" STR:STARTS-WITH?
   s s" maximum input length is" STR:CONTAINS? or ;

: SIZE-MESSAGE? ( JSON:value -- bool )
   {: v :}
   v JSON:STRING? 0= if false exit then
   v [: SIZE-TEXT? ;] JSON:WITH-STRING ;

\ The test's answer for a value present, false for none.
: FOUND? ( option<JSON:value> [ JSON:value -- bool ] -- bool )
   {: test :}
   MATCH option
      none OF false ENDOF
      some OF test execute ENDOF
   ;MATCH ;

\ Whether OpenAI's error object names a rejection for size: by its code, or by
\ its message, as an embeddings rejection with a null code does.
: OPENAI-SIZE? ( JSON:value -- bool )
   {: v :}
   v s" code" JSON:FIND [: SIZE-CODE? ;] FOUND?
   v s" message" JSON:FIND [: SIZE-MESSAGE? ;] FOUND? or ;

\ The reply's error member: Ollama's text, or OpenAI's object.
: SIZE-ERROR? ( JSON:value -- bool )
   {: v :}
   v JSON:STRING? if v [: OLLAMA-SIZE? ;] JSON:WITH-STRING exit then
   v JSON:OBJECT? if v OPENAI-SIZE? exit then
   false ;

\ The provider's message, kept from the reply's error member: the member
\ itself when a string, as Ollama sends it, else its message, as OpenAI and
\ Azure send it.
: ERROR-TEXT ( JSON:value ^call -- )
   {: v c :}
   v JSON:OBJECT? if
      v s" message" JSON:FIND MATCH option
         none OF exit ENDOF
         some OF ENDOF
      ;MATCH
   else v then {: m :}
   m JSON:STRING? 0= if exit then
   m [: c ERROR-BUF REPLACE$ ;] JSON:WITH-STRING ;

\ Keeps the reply's error object's code when it is a string, else empties
\ the call's error code.
: ERROR-CODE ( JSON:value ^call -- )
   {: v c :}
   c ERROR-CODE-BYTES {: b:^ :}
   b 0 VEC:RESIZE
   v JSON:OBJECT? 0= if exit then
   v s" code" JSON:FIND MATCH option
      none OF exit ENDOF
      some OF ENDOF
   ;MATCH {: m :}
   m JSON:STRING? 0= if exit then
   m [: b VEC:APPEND ;] JSON:WITH-STRING ;

TYPED-VARIABLE WINDOW-LIST nullable<window> SCRATCH-ONLY
\ Held for the list and a window's arithmetic only.
TASK:FACILITY WINDOW-LOCK
WINDOW-LOCK TASK:FACILITY-INIT

: WITH-WINDOW-LOCK ( R [ R -- S ] -- S )
   WINDOW-LOCK TASK:GET [: WINDOW-LOCK TASK:RELEASE ;] finally ;

\ The model the call's send names.
: SENT-MODEL$ ( ^call -- str )
   {: c :}
   c MODEL-CALL:KIND @ MATCH call-kind
      chat OF c GEN$ ENDOF
      embed OF c EMBED-MODEL$ ENDOF
      tally OF c GEN$ ENDOF
      compaction OF c GEN$ ENDOF
   ;MATCH ;

\ The tier the call's send names; an embedding names none.
: SENT-TIER$ ( ^call -- str )
   {: c :}
   c MODEL-CALL:KIND @ MATCH call-kind
      chat OF c TIER$ ENDOF
      embed OF s" " ENDOF
      tally OF c TIER$ ENDOF
      compaction OF c TIER$ ENDOF
   ;MATCH ;

\ The sha256 of the call's base URL, key item, model and tier sent,
\ NUL-separated, which keys its window; valid until HASH-WORK's next use.
: WINDOW-KEY$ ( ^call -- str )
   {: c :}
   c HASH-WORK {: w :}
   w SHA256-BEGIN
   w c BASE$ SHA256-FEED  w s\" \x00" SHA256-FEED
   w c KEY-SPEC$ SHA256-FEED  w s\" \x00" SHA256-FEED
   w c SENT-MODEL$ SHA256-FEED  w s\" \x00" SHA256-FEED
   w c SENT-TIER$ SHA256-FEED
   w w SHA256-CTX-BYTES + SHA256-END
   w SHA256-CTX-BYTES + 32 >str ;

\ A spent quota follows the resolved credential at a base, not the store's
\ item name, model or tier. KEY-DIGEST keeps only its fingerprint.
: QUOTA-KEY$ ( ^call -- str )
   {: c :}
   c HASH-WORK {: w :}
   c RECEIPT RECEIPT-QUOTA-KEY SPAN:$ {: key:str :}
   [: w SHA256-BEGIN
      w s\" quota\x00" SHA256-FEED
      w c BASE$ SHA256-FEED  w s\" \x00" SHA256-FEED
      c KEYED? if w c RECEIPT RECEIPT-KEY-DIGEST SPAN:$ SHA256-FEED then
      w key STR:DATA SHA256-END ;]
   [: 0 c HASH-SPAN SPAN:FILL ;] finally
   key ;

\ The window after w and true when w is a window not keyed so, else w and
\ false.
: WINDOW-SEEK ( nullable<window> str -- nullable<window> bool )
   {: w key:str :}
   w MATCH nullable
      none OF w false ENDOF
      some OF
         dup WINDOW-KEY SPAN:$ key STR:=
         if drop w false else WINDOW-NEXT @ true then
      ENDOF
   ;MATCH ;

\ Under WINDOW-LOCK: the window keyed so, none for none.
: KEYED-WINDOW ( str -- nullable<window> )
   {: key:str :}
   WINDOW-LIST @ begin key WINDOW-SEEK 0= until ;

\ Under WINDOW-LOCK: the window keyed so, a new one with zero meters when none
\ is.
: WINDOW-FOR ( str -- ^window )
   {: key:str :}
   key KEYED-WINDOW MATCH nullable
      none OF ENDOF
      some OF exit ENDOF
   ;MATCH
   HEAP:ALLOCATOR [type] window ALLOC:NEW {: r:^ :}
   key r WINDOW-KEY SPAN:COPY
   WINDOW-LIST @ r WINDOW-NEXT !
   r NULLABLE:SOME WINDOW-LIST !  r ;

\ What a head reported of one meter: its limit, what is left and the ms
\ until it is whole; limit -1 unless its three headers all parse.
STRUCTURE gauge
   FIELD limit n
   FIELD left n
   FIELD reset n
;STRUCTURE

: READ? ( gauge -- bool ) GAUGE-UNMAKE 2drop 0< 0= ;

\ The meter's limit, -1 while none was reported.
: SEEN-LIMIT ( ^meter -- n )
   {: m :}
   m METER-SEEN @ if m METER-LIMIT @ else -1 then ;

\ Takes the gauge into the meter at the TIME:MONO-NS; answers whether it
\ gave the meter its first limit or a new one.
: METER-TAKE ( gauge n ^meter -- bool )
   {: g:gauge now:n m :}
   g GAUGE-UNMAKE {: limit:n left:n reset:n :}
   limit 0< if false exit then
   m METER-SEEN @ 0= m METER-LIMIT @ limit <> or
   true m METER-SEEN !
   limit m METER-LIMIT !  left m METER-LEFT !  now m METER-TOLD !
   left limit < if
      limit left - m METER-GAIN !  reset m METER-SPAN !
   then ;

\ Under WINDOW-LOCK: WINDOW-TAKE's part, on the window at the TIME:MONO-NS.
: TAKE-GAUGES ( gauge gauge gauge n ^window -- n n n bool )
   {: rq:gauge tk:gauge pj:gauge now:n r :}
   rq now r WINDOW-REQUESTS METER-TAKE
   tk now r WINDOW-TOKENS METER-TAKE or
   pj now r WINDOW-PROJECT METER-TAKE or {: changed:bool :}
   r WINDOW-REQUESTS SEEN-LIMIT
   r WINDOW-TOKENS SEEN-LIMIT
   r WINDOW-PROJECT SEEN-LIMIT
   changed ;

\ Takes a head's requests, tokens and project tokens gauges into the window
\ keyed so. Answers the window's three SEEN-LIMITs and whether one is new.
: WINDOW-TAKE ( gauge gauge gauge str n -- n n n bool )
   {: rq:gauge tk:gauge pj:gauge key:str now:n :}
   [: rq tk pj now key WINDOW-FOR TAKE-GAUGES ;] WITH-WINDOW-LOCK ;

\ The index past the bytes of the text from at on that pass the test.
: RUN-END ( str n [ n -- bool ] -- n )
   {: s:str at:n test :}
   at begin dup s STR:LEN < while
      dup s STR:DATA + c@ test execute 0= if exit then 1+
   repeat ;

\ The number the 1 to 9 digits from..to spell, -1 for none or more.
: DIGITS-AT ( str n n -- n )
   {: s:str from:n to:n :}
   to from - {: k:n :}
   k 1 < k 9 > or if -1 exit then
   s from k STR:SLICE STR:PARSE-POS MATCH option
      none OF -1 ENDOF
      some OF ENDOF
   ;MATCH ;

: TEN-POWER ( n -- n ) 1 swap 0 ?do 10 * loop ;

\ The ms in a reset duration's unit, 0 for a text that names none.
: UNIT-MS ( str -- n )
   {: u:str :}
   u s" h" STR:= if 3600000 exit then
   u s" m" STR:= if 60000 exit then
   u s" s" STR:= if 1000 exit then
   u s" ms" STR:= if 1 exit then
   0 ;

: LOWER? ( n -- bool ) dup [char] a < 0= swap [char] z > 0= and ;

\ The whole ms of the duration term from at, digits, an optional fraction
\ and a unit, and the index past it; -1 ms when it does not parse.
: TERM-MS ( str n -- n n )
   {: s:str at:n :}
   s at [: STR:DIGIT? ;] RUN-END {: whole-end:n :}
   s at whole-end DIGITS-AT {: whole:n :}
   whole-end s STR:LEN < if whole-end s STR:DATA + c@ [char] . =
   else false then {: dotted:bool :}
   dotted if whole-end 1+ else whole-end then {: part-at:n :}
   s part-at [: STR:DIGIT? ;] RUN-END {: part-end:n :}
   dotted if s part-at part-end DIGITS-AT else 0 then {: part:n :}
   s part-end [: LOWER? ;] RUN-END {: unit-end:n :}
   s part-end unit-end part-end - STR:SLICE UNIT-MS {: unit:n :}
   whole 0< part 0< or unit 0= or if -1 unit-end exit then
   whole unit *  part unit * part-end part-at - TEN-POWER /  +
   unit-end ;

\ The ms a reset header's duration gives, such as 1s, 6m0s, 120ms or 1.5s, in
\ hours, minutes, seconds and ms; -1 for an empty or any other text.
: RESET-MS ( str -- n )
   {: s:str :}
   s STR:LEN 0= if -1 exit then
   0 0 begin {: at:n total:n :}
      at s STR:LEN < 0= if total exit then
      s at TERM-MS {: ms:n next:n :}
      ms 0< if -1 exit then
      next total ms +
   again ;

\ Whether the header line's name is the name, letters in any case.
: HEADER-NAMED? ( str str -- bool )
   {: line:str name:str :}
   line STR:LEN name STR:LEN > 0= if false exit then
   line STR:DATA name STR:LEN + c@ [char] : <> if false exit then
   line 0 name STR:LEN STR:SLICE name STR:=CI ;

\ The trimmed value of the first header in the head named so, and true; false
\ when none is.
: FIND-HEADER ( str str -- str bool )
   {: head:str name:str :}
   0 begin {: at:n :}
      head STR:LF at STR:SPLIT-NEXT {: line:str next:n more:bool :}
      more 0= if line false exit then
      line name HEADER-NAMED? if
         line name STR:LEN 1+ line STR:LEN name STR:LEN - 1- STR:SLICE
         STR:TRIM true exit
      then
      next
   again ;

\ The head's header named so as a whole number, -1 for none or another text.
: HEADER-N ( str str -- n )
   FIND-HEADER {: v:str found:bool :}
   found 0= if -1 exit then
   v STR:PARSE-POS MATCH option
      none OF -1 ENDOF
      some OF ENDOF
   ;MATCH ;

\ The head's reset header named so in ms, -1 for none or another text.
: HEADER-MS ( str str -- n )
   FIND-HEADER {: v:str found:bool :}
   found 0= if -1 exit then
   v RESET-MS ;

\ What the head reports in its limit, remaining and reset headers named so.
: GAUGE-OF ( str str str str -- gauge )
   {: head:str limit-name:str left-name:str reset-name:str :}
   head limit-name HEADER-N  head left-name HEADER-N  head reset-name HEADER-MS
   {: limit:n left:n ms:n :}
   left 0< ms 0< or if -1 0 0 GAUGE-MAKE exit then
   limit left ms GAUGE-MAKE ;

\ Whether the call's sends keep a rate-limit window: chats and embeddings.
: WINDOWED? ( ^call -- bool )
   MODEL-CALL:KIND @ MATCH call-kind
      chat OF true ENDOF
      embed OF true ENDOF
      tally OF false ENDOF
      compaction OF false ENDOF
   ;MATCH ;


: MAX! ( n ^n -- )
   {: v:n cell:^ :}
   cell @ v max cell ! ;

\ A throttled call's window takes no send for the wait its reply asked so far,
\ or for the later wait it keeps.
: THROTTLE-WINDOW ( ^call -- )
   {: c :}
   c WINDOW-KEY$ {: key:str :}
   c RECEIPT RECEIPT-RETRY-AFTER @ RETRY-SECONDS-MAX min
   1000 * TIME:NS-PER-MS * {: wait:n :}
   TIME:MONO-NS {: now:n :}
   [: now wait + key WINDOW-FOR WINDOW-UNTIL MAX! ;]
   WITH-WINDOW-LOCK ;

: WINDOW-WAIT ( ^call -- )
   dup WINDOWED? if THROTTLE-WINDOW else drop then ;

\ Keeps that the provider throttled the send; a WINDOWED? call's window takes the
\ wait its reply asked so far: an error object's, or a 429's Retry-After.
: THROTTLED! ( ^call -- )
   {: c :}
   true c LEDGER LEDGER-THROTTLED !
   c WINDOW-WAIT ;

\ Keeps the longest wait, in seconds, the send's reply asked for; a WINDOWED?
\ call throttled before it came takes it into its window too.
: RETRY-AFTER! ( n ^call -- )
   {: seconds:n c :}
   c RECEIPT RECEIPT-RETRY-AFTER {: kept:^ :}
   kept @ seconds max kept !
   c LEDGER LEDGER-THROTTLED @ if c WINDOW-WAIT then ;


\ How long a held send waits to sense its window again when its charge and
\ the charges out pass a meter's limit: only their heads make room.
1000 constant HEADS-WAIT-MS

\ Whether a meter paces sends: reported, and short in a report.
: PACING? ( ^meter -- bool )
   {: m :}
   m METER-SEEN @ m METER-GAIN @ 0 > and ;

\ The meter's level at the TIME:MONO-NS: what was left, refilled since, at
\ most its limit; a span of 0, a reset of 0s, refills it at once.
: LEVEL ( n ^meter -- n )
   {: now:n m :}
   m METER-SPAN @ 0= if m METER-LIMIT @ exit then
   now m METER-TOLD @ - TIME:NS-PER-MS /
   m METER-GAIN @ * m METER-SPAN @ /
   m METER-LEFT @ +  m METER-LIMIT @ min ;

: CAPPED ( n ^meter -- n )
   {: amount:n m :}
   m METER-SEEN @ if amount m METER-LIMIT @ min else amount then ;

\ When the meter has room for the amount on top of what is out: now if it
\ has or does not pace, else a later TIME:MONO-NS.
: ROOM-AT ( n n ^meter -- n )
   {: amount:n now:n m :}
   m PACING? 0= if now exit then
   m METER-OUT @ amount + {: want:n :}
   now m LEVEL want >= if now exit then
   want m METER-LIMIT @ > if HEADS-WAIT-MS TIME:NS-PER-MS * now + exit then
   m METER-GAIN @ {: gain:n :}
   want m METER-LEFT @ - m METER-SPAN @ * gain 1- + gain /
   TIME:NS-PER-MS * m METER-TOLD @ + ;

\ The amounts a send of so many tokens charges a window's requests, tokens and
\ project tokens meters.
: AMOUNTS ( n ^window -- n n n )
   {: tokens:n r :}
   1 r WINDOW-REQUESTS CAPPED
   tokens r WINDOW-TOKENS CAPPED
   tokens r WINDOW-PROJECT CAPPED ;

\ When the window has room for the amounts: the latest of its until and each
\ meter's ROOM-AT, now when it has room now.
: WINDOW-ROOM ( n n n n ^window -- n )
   {: rq:n tk:n pj:n now:n r :}
   rq now r WINDOW-REQUESTS ROOM-AT
   tk now r WINDOW-TOKENS ROOM-AT max
   pj now r WINDOW-PROJECT ROOM-AT max
   r WINDOW-UNTIL @ max ;

\ The calling task's charges out, linked by their next. The main thread has no
\ OWNER-END: it ends only with the process.
TASK:+USER CHARGES nullable<charge>
TASK:+USER PROBES nullable<receipt>

: UNLINK-PROBE ( ^receipt -- )
   {: r :}
   r NULLABLE:SOME {: it :}
   PROBES
   begin dup @ it <> while
      @ MATCH nullable
         none OF exit ENDOF
         some OF RECEIPT-QUOTA-NEXT ENDOF
      ;MATCH
   repeat
   r RECEIPT-QUOTA-NEXT @ swap ! ;

\ Under WINDOW-LOCK, releases a probe reservation before its receipt dies.
: DROP-PROBE ( ^receipt -- )
   {: r :}
   r RECEIPT-QUOTA-WINDOW @ MATCH nullable
      none OF exit ENDOF
      some OF ENDOF
   ;MATCH {: w :}
   false w WINDOW-QUOTA-PROBE !
   NULLABLE:NONE r RECEIPT-QUOTA-WINDOW !
   r UNLINK-PROBE ;

: PROBE-DROP ( ^call -- )
   RECEIPT [: DROP-PROBE ;] WITH-WINDOW-LOCK ;

: DROP-FIRST-PROBE ( -- bool )
   PROBES @ MATCH nullable
      none OF false ENDOF
      some OF [: DROP-PROBE ;] WITH-WINDOW-LOCK true ENDOF
   ;MATCH ;

\ The minimum time before any other call looks at an outstanding probe.
1000 constant PROBE-WAIT-MS

\ Under WINDOW-LOCK, admit one probe when the exhausted account is due.
: QUOTA-ROOM ( ^window n bool ^receipt -- n )
   {: w:^ now:n claim:bool r:^ :}
   w WINDOW-QUOTA-STRIKES @ 0= if 0 exit then
   r RECEIPT-QUOTA-WINDOW @ MATCH nullable
      some OF drop 0 exit ENDOF
      none OF ENDOF
   ;MATCH
   w WINDOW-UNTIL @ now > if w WINDOW-UNTIL @ exit then
   w WINDOW-QUOTA-PROBE @ if now PROBE-WAIT-MS TIME:NS-PER-MS * + exit then
   claim 0= if 0 exit then
   true w WINDOW-QUOTA-PROBE !
   w NULLABLE:SOME r RECEIPT-QUOTA-WINDOW !
   PROBES @ r RECEIPT-QUOTA-NEXT !
   r NULLABLE:SOME PROBES !
   0 ;

: QUOTA-DUE ( bool ^call -- n )
   {: claim:bool c :}
   c RECEIPT RECEIPT-QUOTA-KEY SPAN:$ {: key:str :}
   [: key KEYED-WINDOW MATCH nullable
      none OF 0 ENDOF
      some OF TIME:MONO-NS claim c RECEIPT QUOTA-ROOM ENDOF
   ;MATCH ;] WITH-WINDOW-LOCK ;

public
\ Milliseconds until another account probe may be admitted after E-QUOTA;
\ zero when eligible or the last call did not end in E-QUOTA.
: QUOTA-REST-MS ( ^call -- n )
   {: c :} c REQUIRE-OPEN
   c RECEIPT RECEIPT-OUTCOME @ E-QUOTA <> if 0 exit then
   false c QUOTA-DUE TIME:MONO-NS - 0 max TIME:NS-PER-MS 1- + TIME:NS-PER-MS / ;
private

\ Account probes have their own exponential rest, independent of the
\ caller's transient resend policy.
: QUOTA-MS ( ^window -- n )
   {: w :}
   FIRST-REST-MS w WINDOW-QUOTA-STRIKES @ 1- DOUBLINGS-MAX min lshift
   RETRY-SECONDS-MAX 1000 * min ;

: QUOTA-LANDED ( n n ^window ^call -- )
   {: fault:n now:n w:^ c :}
   c RECEIPT {: r :}
   r RECEIPT-QUOTA-WINDOW @ MATCH nullable
      none OF false ENDOF
      some OF drop true ENDOF
   ;MATCH {: probe:bool :}
   fault E-QUOTA = if
      w WINDOW-QUOTA-STRIKES @ 0= r RECEIPT-QUOTA-FIRST !
      w WINDOW-QUOTA-STRIKES @ 0= probe or if
         w WINDOW-QUOTA-STRIKES @ 1+ DOUBLINGS-MAX min w WINDOW-QUOTA-STRIKES !
         now w QUOTA-MS TIME:NS-PER-MS * + w WINDOW-UNTIL MAX!
      then
      now r RECEIPT-RETRY-AFTER @ RETRY-SECONDS-MAX min 1000 * TIME:NS-PER-MS * + w WINDOW-UNTIL MAX!
   else probe if
      fault 0= if true r RECEIPT-QUOTA-CLEARED ! 0 w WINDOW-QUOTA-STRIKES !  0 w WINDOW-UNTIL !
      else now w QUOTA-MS TIME:NS-PER-MS * + w WINDOW-UNTIL MAX! then
   then then
   r DROP-PROBE ;

\ A live exhausted response establishes the account rest; only a probe
\ advances or clears the rest. A replay never changes the provider's state.
: QUOTA-RESULT ( n ^call -- )
   {: fault:n c :}
   c RECEIPT RECEIPT-QUOTA-WINDOW @ MATCH nullable
      some OF {: w :} [: fault TIME:MONO-NS w c QUOTA-LANDED ;] WITH-WINDOW-LOCK exit ENDOF
      none OF ENDOF
   ;MATCH
   fault E-QUOTA <> if exit then
   c RECEIPT RECEIPT-QUOTA-KEY SPAN:$ {: key:str :}
   [: fault TIME:MONO-NS key WINDOW-FOR c QUOTA-LANDED ;] WITH-WINDOW-LOCK ;

\ Unlinks the charge from the calling task's charges out, where it must be.
: UNLINK ( ^charge -- )
   {: g :}
   g NULLABLE:SOME {: it :}
   CHARGES
   begin dup @ it <> while
      @ MATCH nullable
         none OF exit ENDOF
         some OF CHARGE-NEXT ENDOF
      ;MATCH
   repeat
   g CHARGE-NEXT @ swap ! ;

\ Gives the charge back to its window's meters, once.
: GIVE-BACK ( ^charge -- )
   {: g :}
   g CHARGE-WINDOW @ MATCH nullable
      none OF exit ENDOF
      some OF ENDOF
   ;MATCH {: r:^ :}
   NULLABLE:NONE g CHARGE-WINDOW !
   g UNLINK
   [: g CHARGE-REQUESTS @ negate r WINDOW-REQUESTS METER-OUT +!
      g CHARGE-TOKENS @ negate r WINDOW-TOKENS METER-OUT +!
      g CHARGE-PROJECT @ negate r WINDOW-PROJECT METER-OUT +! ;]
   WITH-WINDOW-LOCK ;

\ The first charge the calling task has out given back; false when it has
\ none.
: GIVE-FIRST ( -- bool )
   CHARGES @ MATCH nullable
      none OF false ENDOF
      some OF GIVE-BACK true ENDOF
   ;MATCH ;

\ An ending task's cleanup: gives back every charge it has out.
: OWNER-END ( -- )
   begin GIVE-FIRST 0= until
   begin DROP-FIRST-PROBE 0= until ;

\ Adds the amounts to the window's meters' out and keeps them, with the window, as
\ the call's charge, on the calling task's charges out.
: TAKE-CHARGE ( n n n ^window ^call -- )
   {: rq:n tk:n pj:n r:^ c :}
   rq r WINDOW-REQUESTS METER-OUT +!
   tk r WINDOW-TOKENS METER-OUT +!
   pj r WINDOW-PROJECT METER-OUT +!
   c RECEIPT RECEIPT-CHARGE {: g :}
   r NULLABLE:SOME g CHARGE-WINDOW !
   rq g CHARGE-REQUESTS !
   tk g CHARGE-TOKENS !  pj g CHARGE-PROJECT !
   CHARGES @ g CHARGE-NEXT !  g NULLABLE:SOME CHARGES ! ;

\ The tokens a send charges its window: a token per 4 bytes of its request
\ body, and for a chat at least its output limit.
: SEND-TOKENS ( ^call -- n )
   {: c :}
   c BODY-LEN 4 / {: input:n :}
   c MODEL-CALL:KIND @ MATCH call-kind
      chat OF c MAX-OUTPUT-CELL @ input max ENDOF
      embed OF input ENDOF
      tally OF input ENDOF
      compaction OF input ENDOF
   ;MATCH ;

\ Under WINDOW-LOCK: 0 when the window has room for the call's send at now and
\ has taken its charge, else the TIME:MONO-NS it has room at.
: TRY-CHARGE ( ^window n ^call -- n )
   {: r:^ now:n c :}
   c SEND-TOKENS r AMOUNTS {: rq:n tk:n pj:n :}
   rq tk pj now r WINDOW-ROOM {: due:n :}
   due now > if due exit then
   rq tk pj r c TAKE-CHARGE
   0 ;

\ 0 when the call's window has room for its send and took its charge, else
\ the TIME:MONO-NS it has room at; a key with no window holds nothing.
\ Under WINDOW-LOCK: WINDOW-DUE's part, on the window keyed so.
: DUE-AT ( nullable<window> ^call -- n )
   {: w c :}
   w MATCH nullable
      none OF 0 ENDOF
      some OF TIME:MONO-NS c TRY-CHARGE ENDOF
   ;MATCH ;

: WINDOW-DUE ( ^call -- n )
   {: c :}
   c WINDOW-KEY$ {: key:str :}
   [: key KEYED-WINDOW c DUE-AT ;] WITH-WINDOW-LOCK ;

: UNCHARGE ( ^call -- ) RECEIPT RECEIPT-CHARGE GIVE-BACK ;

\ A meter's left and limit as last reported, -1 and -1 before its first
\ report.
: SHOWN ( ^meter -- n n )
   {: m :}
   m METER-SEEN @ 0= if -1 -1 exit then
   m METER-LEFT @ m METER-LIMIT @ ;

\ The call's window as lines show it: tokens left and limit, requests left
\ and limit, and tokens out; -1 each and 0 out for a key with no window.
\ Under WINDOW-LOCK: WINDOW-SHOWN's part, on the window keyed so.
: METERS-SHOWN ( nullable<window> -- n n n n n )
   MATCH nullable
      none OF -1 -1 -1 -1 0 exit ENDOF
      some OF ENDOF
   ;MATCH {: r:^ :}
   r WINDOW-TOKENS SHOWN r WINDOW-REQUESTS SHOWN
   r WINDOW-TOKENS METER-OUT @ ;

: WINDOW-SHOWN ( ^call -- n n n n n )
   {: c :}
   c WINDOW-KEY$ {: key:str :}
   [: key KEYED-WINDOW METERS-SHOWN ;] WITH-WINDOW-LOCK ;

: METER+ ( str n n -- )
   {: unit:str left:n limit:n :}
   unit LOG:TEXT+ s"  " LOG:TEXT+ left LOG:INT+
   s"  of " LOG:TEXT+ limit LOG:INT+ ;

\ Writes the lead, then the tokens and the requests meters that were
\ reported, comma-separated; nothing when neither was.
: METERS+ ( str n n n n -- )
   {: lead:str tk-left:n tk-limit:n rq-left:n rq-limit:n :}
   tk-limit 0< rq-limit 0< and if exit then
   lead LOG:TEXT+
   tk-limit 0< 0= if s" tokens" tk-left tk-limit METER+ then
   tk-limit 0< 0= rq-limit 0< 0= and if s" , " LOG:TEXT+ then
   rq-limit 0< 0= if s" requests" rq-left rq-limit METER+ then ;

\ OpenAI's error codes for a send it throttled.
: THROTTLE-CODE? ( JSON:value -- bool )
   {: v :}
   v s" rate_limit_exceeded" JSON:STRING=
   v s" slow_down" JSON:STRING= or ;

\ OpenAI's error codes that a payment or a raised limit clears:
\ https://developers.openai.com/api/docs/guides/rate-limits (429 errors).
: QUOTA-CODE? ( JSON:value -- bool )
   {: v :}
   v s" insufficient_quota" JSON:STRING=
   v s" billing_not_active" JSON:STRING= or
   v s" credit_balance_exhausted" JSON:STRING= or
   v s" api_key_spend_limit_exceeded" JSON:STRING= or
   v s" project_spend_limit_exceeded" JSON:STRING= or
   v s" organization_spend_limit_exceeded" JSON:STRING= or
   v s" organization_usage_limit_exceeded" JSON:STRING= or ;

\ Whether the error member says the key's quota is spent, by its code or by
\ the type insufficient_quota, which such an error can have whatever its code:
\ https://developers.openai.com/api/docs/guides/error-codes
: QUOTA-ERROR? ( JSON:value -- bool )
   {: v :}
   v JSON:OBJECT? 0= if false exit then
   v s" type" JSON:FIND [: s" insufficient_quota" JSON:STRING= ;] FOUND?
   v s" code" JSON:FIND [: QUOTA-CODE? ;] FOUND? or ;

\ The whole seconds the text gives, 0 for any other text.
: SECONDS ( str -- n )
   STR:PARSE-POS MATCH option
      none OF 0 ENDOF
      some OF ENDOF
   ;MATCH ;

\ The seconds an error's headers ask in retry-after to wait, 0 for none.
: HEADERS-WAIT ( JSON:value -- n )
   {: v :}
   v JSON:OBJECT? 0= if 0 exit then
   v s" retry-after" JSON:FIND MATCH option
      none OF 0 exit ENDOF
      some OF ENDOF
   ;MATCH {: t :}
   t JSON:STRING? 0= if 0 exit then
   t [: SECONDS ;] JSON:WITH-STRING ;

\ The seconds a failed reply's error object asks to wait, 0 for none: OpenAI
\ sends the reply's HTTP headers before the response fails, so an error event
\ holds its own.
: ERROR-WAIT ( JSON:value -- n )
   s" headers" JSON:FIND MATCH option
      none OF 0 ENDOF
      some OF HEADERS-WAIT ENDOF
   ;MATCH ;

\ Keeps the wait an error object asks for and whether its code says the send
\ was throttled.
: KEEP-BACKOFF ( JSON:value ^call -- )
   {: e c :}
   e ERROR-WAIT c RETRY-AFTER!
   e s" code" JSON:FIND [: THROTTLE-CODE? ;] FOUND? if c THROTTLED! then ;

: ERROR-BODY ( JSON:value ^call -- )
   {: v c :}
   v JSON:OBJECT? 0= if exit then
   v s" error" JSON:FIND MATCH option
      none OF exit ENDOF
      some OF ENDOF
   ;MATCH {: e :}
   e c ERROR-TEXT
   e c ERROR-CODE
   e JSON:OBJECT? if e c KEEP-BACKOFF then ;

\ A failed reply's body, none when it is not JSON.
: FAILED-BODY ( ^call -- option<JSON:value> )
   {: c :}
   [: c RESPONSE$ JSON:PARSE ;] catch {: v code:n :}
   code 0= if v OPTION:SOME exit then
   code JSON:INPUT-FAULT? if OPTION:NONE exit then
   code throw ;

\ Keeps a failed reply's provider message, wait and throttle, when its body
\ names them.
: KEEP-ERROR ( option<JSON:value> ^call -- )
   {: body c :}
   body MATCH option
      none OF ENDOF
      some OF c ERROR-BODY ENDOF
   ;MATCH ;

: SIZE-BODY? ( JSON:value -- bool )
   {: v :}
   v JSON:OBJECT? 0= if false exit then
   v s" error" JSON:FIND [: SIZE-ERROR? ;] FOUND? ;

: QUOTA-BODY? ( JSON:value -- bool )
   {: v :}
   v JSON:OBJECT? 0= if false exit then
   v s" error" JSON:FIND [: QUOTA-ERROR? ;] FOUND? ;

\ Whether a failed reply rejects the request for its size: HTTP 413, or a 400
\ whose body names the rejection.
: SIZE-REJECTION? ( option<JSON:value> ^call -- bool )
   {: body c :}
   c MODEL-CALL:HTTP-STATUS @ 413 = if true exit then
   c MODEL-CALL:HTTP-STATUS @ 400 <> if false exit then
   body [: SIZE-BODY? ;] FOUND? ;


\ Room in the response buffer for at least one byte past those received, and
\ for SCRATCH-INITIAL, as a chat's first event leaves the buffer no block.
: GROW-REPLY ( ^call -- ^call )
   {: c :}
   c RESPONSE-BUF {: buf:^ :}
   buf buf BUF:LEN@ BUF:BLEN>N 1+ SCRATCH-INITIAL max BUF:N>BLEN BUF:ENSURE
   c ;


: MODEL-ERROR? ( JSON:value -- bool )
   {: v :}
   v JSON:OBJECT? 0= if false exit then
   v s" code" JSON:FIND [: s" model_not_found" JSON:STRING= ;] FOUND? ;

\ Whether a failed reply's body says the key's project has no such model:
\ OpenAI answers so with 403 as well as 404.
: MODEL-BODY? ( JSON:value -- bool )
   {: v :}
   v JSON:OBJECT? 0= if false exit then
   v s" error" JSON:FIND [: MODEL-ERROR? ;] FOUND? ;

\ The fault a rejected reply's status and body name when the body names
\ neither a rejection for size nor a spent quota.
: STATUS-FAULT ( CURL:http-status option<JSON:value> -- n )
   {: status:CURL:http-status body :}
   status CURL:UNAVAILABLE? if E-UNAVAILABLE exit then
   status CURL:HTTP-STATUS>N {: code:n :}
   code 403 = body [: MODEL-BODY? ;] FOUND? and if E-CONFIG exit then
   code 401 = code 403 = or if E-KEY exit then
   code 404 = if E-CONFIG exit then
   E-HTTP ;


\ Throws E-CONFIG with the text: the expected model, the one sent and, as the
\ fix, the words that set it and the reply's status.
: MODEL-REJECT ( str str str ^call -- )
   {: want:str model:str setters:str c :}
   REASON:OPEN REASON:EXPECTED want REASON:APPEND
   model FOUND-FIX
   s" pass " REASON:APPEND setters REASON:APPEND
   s"  a model the provider serves: it answered status " REASON:APPEND
   c MODEL-CALL:HTTP-STATUS @ FMT:INT$ REASON:APPEND
   E-CONFIG REASON:STOP ;

\ Throws STATUS-FAULT's E-CONFIG, naming the model the call's kind sent.
: UNKNOWN-MODEL ( ^call -- )
   {: c :}
   c MODEL-CALL:KIND @ MATCH call-kind
      chat OF false ENDOF
      embed OF true ENDOF
      tally OF false ENDOF
      compaction OF false ENDOF
   ;MATCH {: embed:bool :}
   embed if
      s" an embedding model the provider serves" c EMBED-MODEL$
      s" EMBEDDING-MODEL! or OLLAMA!" c MODEL-REJECT
   then
   s" a generation model the provider serves" c GEN$
   s" GENERATION-MODEL! or PURPOSE-MODEL!" c MODEL-REJECT ;

\ OpenAI's code for a key it rejects, which its error-code guide does not list
\ and its own client reads:
\ https://github.com/openai/openai-cli/blob/main/internal/app/api_auth_guidance.go
: KEY-CODE$ ( -- str ) s" invalid_api_key" ;

\ Whether an E-KEY reply says the provider does not know the key: by its code,
\ or by a 401 that names none, which only other credentials mend (RFC 9110
\ 15.5.2). A 403, or a 401 with another code, is mended at the provider.
: WRONG-KEY? ( ^call -- bool )
   {: c :}
   c ERROR-CODE-BYTES VEC:BYTES {: named:str :}
   named KEY-CODE$ STR:= if true exit then
   named STR:LEN 0= c MODEL-CALL:HTTP-STATUS @ 401 = and ;

\ Keeps, for the fault E-KEY of a reply to a call that sent its key, how the
\ provider refused the key, and a wrong key's digest. The reply's code and
\ status are kept before this.
: KEEP-REJECTED-KEY ( n ^call -- )
   {: fault:n c :}
   fault E-KEY = c KEYED? and 0= if exit then
   c WRONG-KEY? 0= if construct key-fault rejected c KEY-FAULT! exit then
   construct key-fault wrong c KEY-FAULT!
   c KEEP-REFUSED ;

\ Throws the fault of a rejected reply's status, E-QUOTA when its body says
\ the quota is spent; a key the provider rejected keeps that it did, and a
\ send answered 429 that it was throttled.
: STATUS-THROW ( CURL:http-status option<JSON:value> ^call -- )
   {: status:CURL:http-status body c :}
   status CURL:HTTP-STATUS>N 429 = if c THROTTLED! then
   body [: QUOTA-BODY? ;] FOUND? if E-QUOTA throw then
   status body STATUS-FAULT {: fault:n :}
   fault c KEEP-REJECTED-KEY
   fault E-CONFIG = if c UNKNOWN-MODEL then
   fault throw ;


: CALL-HANDLE ( ^call -- CURL:handle )
   MODEL-CALL:HANDLE @ MATCH option
      none OF E-STATE throw ENDOF
      some OF ENDOF
   ;MATCH ;

\ CURLE_OPERATION_TIMEDOUT: a send or connect ran past its bound.
28 constant CURL-TIMEOUT
\ CURLE_ABORTED_BY_CALLBACK: CURL's code for a transfer cut or given up.
42 constant CURL-ABORTED

: SENT-WHOLE? ( ^call -- bool )
   {: c :}
   c RECEIPT RECEIPT-UPLOADED @ c BODY-LEN = ;

\ The fault of a transfer that failed with libcurl's code n: E-TIMEOUT when
\ it ran past its bound once its request was sent whole, else E-TRANSPORT.
: TRANSFER-FAULT ( n ^call -- n )
   {: rc:n c :}
   rc CURL-TIMEOUT <> if E-TRANSPORT exit then
   c SENT-WHOLE? if E-TIMEOUT else E-TRANSPORT then ;

\ Keeps the transfer's status, reply and Retry-After, read before the handle
\ is cleaned up; throws the fault of a cut or failed exchange or a rejected
\ reply.
: RECEIPT-CHECK ( ^call -- ^call )
   {: c :}
   c RECEIPT {: r :}
   r RECEIPT-STATUS @ r RECEIPT-CODE @ r RECEIPT-FAULT @ r RECEIPT-CUT @
   {: status:CURL:http-status rc:n fault:n cut:bool :}
   status CURL:HTTP-STATUS>N c MODEL-CALL:HTTP-STATUS !
   c RESPONSE-BUF BUF:LEN@ BUF:BLEN>N c MODEL-CALL:RESPONSE-U !
   cut if E-CANCELLED throw then
   fault 0<> if c FAULT-TEXT-BUF BUFFER$ fault REASON:THROW then
   rc c LEDGER LEDGER-TRANSPORT !
   rc 0<> if rc c TRANSFER-FAULT throw then
   c CALL-HANDLE CURL:RETRY-AFTER c RETRY-AFTER!
   status CURL:HTTP-STATUS>N 200 <> if
      c FAILED-BODY {: body :}
      body c KEEP-ERROR
      body c SIZE-REJECTION? if E-CAPACITY throw then
      status body c STATUS-THROW
   then
   c ;

\ Sets the next exchange: a POST to the url of the body's pieces, which CURL
\ reads until the handle is cleaned up.
: AS-POST ( str ^call -- )
   {: url:str c :}
   c CALL-HANDLE {: h:CURL:handle :}
   h url CURL:URL! c CHECK-STATUS
   h s" POST" dup STR:DATA swap STR:LEN CURL:METHOD! c CHECK-STATUS
   c REQUEST {: q :}
   h q REQUEST-PIECES @ q REQUEST-CODED @ BORROW-PARTS! c CHECK-STATUS ;

\ The object's member under the name; none is E-RESPONSE.
: MEMBER ( JSON:value str -- JSON:value )
   JSON:FIND MATCH option
      none OF E-RESPONSE throw ENDOF
      some OF ENDOF
   ;MATCH ;

: STRING-MEMBER ( JSON:value str -- JSON:value )
   MEMBER {: s :}
   s JSON:STRING? 0= if E-RESPONSE throw then
   s ;

: ARRAY-MEMBER ( JSON:value str -- JSON:value )
   MEMBER {: a :}
   a JSON:ARRAY? 0= if E-RESPONSE throw then
   a ;

: OBJECT-MEMBER ( JSON:value str -- JSON:value )
   MEMBER {: o :}
   o JSON:OBJECT? 0= if E-RESPONSE throw then
   o ;

\ The string type of an object: an output item, a content part or a stream
\ event; any other value is E-RESPONSE.
: TYPE-OF ( JSON:value -- JSON:value )
   {: v :}
   v JSON:OBJECT? 0= if E-RESPONSE throw then
   v s" type" STRING-MEMBER ;

\ The text of the answer message's output_text part (ANSWER?) is the content;
\ a reply holds one, so a second, in any answer message, is E-RESPONSE.
: READ-TEXT ( JSON:value ^call -- )
   {: p c :}
   c MODEL-CALL:CONTENT-SEEN @ if E-RESPONSE throw then
   p s" text" STRING-MEMBER
   [: c CONTENT-BUF REPLACE$ ;] JSON:WITH-STRING
   c CONTENT-BUF BUF:LEN@ BUF:BLEN>N c MODEL-CALL:CONTENT-U !
   true c MODEL-CALL:CONTENT-SEEN ! ;

: READ-PART ( JSON:value ^call -- )
   {: p c :}
   p TYPE-OF {: t :}
   t s" refusal" JSON:STRING= if E-REFUSED throw then
   t s" output_text" JSON:STRING= if p c READ-TEXT then ;

\ Whether a message's phase marks the answer: null or final_answer does;
\ commentary is a progress note; any other is E-RESPONSE.
: ANSWER-PHASE? ( JSON:value -- bool )
   {: p :}
   p JSON:NULL? if true exit then
   p JSON:STRING? 0= if E-RESPONSE throw then
   p s" final_answer" JSON:STRING= if true exit then
   p s" commentary" JSON:STRING= 0= if E-RESPONSE throw then
   false ;

\ A message with no phase is the answer.
: ANSWER? ( JSON:value -- bool )
   s" phase" JSON:FIND MATCH option
      none OF true ENDOF
      some OF ANSWER-PHASE? ENDOF
   ;MATCH ;

\ Reads the parts of the output item if it is an answer message.
: READ-ITEM ( JSON:value ^call -- )
   {: v c :}
   v TYPE-OF s" message" JSON:STRING= 0= if exit then
   v ANSWER? 0= if exit then
   v s" content" ARRAY-MEMBER [: c READ-PART ;] JSON:EACH ;

: READ-OUTPUT ( JSON:value ^call -- )
   {: v c :}
   false c MODEL-CALL:CONTENT-SEEN !
   0 c MODEL-CALL:CONTENT-U !
   v s" output" ARRAY-MEMBER [: c READ-ITEM ;] JSON:EACH
   c MODEL-CALL:CONTENT-SEEN @ 0= if E-RESPONSE throw then ;

\ A message in a tools reply: E-REFUSED if a part is a refusal and, unless the
\ call is optional, E-RESPONSE if it is an answer (ANSWER?); commentary may
\ stand beside the call.
: TOOL-MESSAGE ( JSON:value bool -- )
   {: v optional:bool :}
   v s" content" ARRAY-MEMBER
   [: TYPE-OF s" refusal" JSON:STRING= if E-REFUSED throw then ;]
   JSON:EACH
   v ANSWER? optional 0= and if E-RESPONSE throw then ;

\ Counts the messages TOOL-MESSAGE admits and the function calls, and skips
\ reasoning and compaction; any other type is E-RESPONSE.
: READ-TOOL ( n n JSON:value bool -- n n )
   {: messages:n calls:n v optional:bool :}
   v TYPE-OF {: t :}
   t s" message" JSON:STRING= if v optional TOOL-MESSAGE messages 1+ calls exit then
   t s" function_call" JSON:STRING= if messages calls 1+ exit then
   t s" compaction" JSON:STRING= if messages calls exit then
   t s" reasoning" JSON:STRING= 0= if E-RESPONSE throw then
   messages calls ;

\ A tools reply answers exactly one function call or, if the call is optional,
\ a message without one, read whole by OUTPUT$; it leaves no content.
: READ-TOOLS ( JSON:value bool ^call -- )
   {: v optional:bool c :}
   0 c MODEL-CALL:CONTENT-U !
   0 0 v s" output" ARRAY-MEMBER [: optional READ-TOOL ;] JSON:EACH
   {: messages:n calls:n :}
   calls 1 = if exit then
   optional calls 0= and messages 0 > and 0= if E-RESPONSE throw then ;

\ An incomplete reply keeps its reason in the content buffer: it has no
\ content.
: READ-INCOMPLETE ( JSON:value ^call -- )
   {: v c :}
   v s" incomplete_details" OBJECT-MEMBER s" reason" STRING-MEMBER
   [: c CONTENT-BUF REPLACE$ ;] JSON:WITH-STRING
   c CONTENT-BUF BUF:LEN@ BUF:BLEN>N c MODEL-CALL:INCOMPLETE-U !
   E-INCOMPLETE throw ;

: KEY-CODE? ( JSON:value -- bool ) KEY-CODE$ JSON:STRING= ;

\ The fault a failed reply's error object names: a spent quota, else by its
\ code; an error that names no code, absent or null, is the provider's own
\ failure, unavailable, since a failure the request causes names its code.
: ERROR-FAULT ( JSON:value -- n )
   {: e :}
   e QUOTA-ERROR? if E-QUOTA exit then
   e s" code" JSON:FIND MATCH option
      none OF E-UNAVAILABLE exit ENDOF
      some OF ENDOF
   ;MATCH {: v :}
   v JSON:NULL? if E-UNAVAILABLE exit then
   v JSON:STRING? 0= if E-HTTP exit then
   v s" context_length_exceeded" JSON:STRING= if E-CAPACITY exit then
   v KEY-CODE? if E-KEY exit then
   v THROTTLE-CODE? if E-UNAVAILABLE exit then
   v s" server_error" JSON:STRING= if E-UNAVAILABLE exit then
   v s" server_is_overloaded" JSON:STRING= if E-UNAVAILABLE exit then
   v s" flex_unavailable" JSON:STRING= if E-TIER exit then
   E-HTTP ;

\ Keeps a failed reply's error message as the call's error text, its code,
\ the wait it asks for and whether its code says the send was throttled or the
\ provider rejected the key; answers the fault it names.
: KEEP-FAILURE ( JSON:value ^call -- n )
   {: e c :}
   e c ERROR-TEXT
   e c ERROR-CODE
   e c KEEP-BACKOFF
   e ERROR-FAULT {: fault:n :}
   fault c KEEP-REJECTED-KEY
   fault ;

: READ-FAILURE ( JSON:value ^call -- )
   {: v c :}
   v s" error" OBJECT-MEMBER c KEEP-FAILURE throw ;

\ Throws the fault of a reply whose status is other than completed.
: REPLY-STATUS ( JSON:value ^call -- )
   {: v c :}
   v s" status" STRING-MEMBER {: st :}
   st s" incomplete" JSON:STRING= if v c READ-INCOMPLETE then
   st s" failed" JSON:STRING= if v c READ-FAILURE then
   st s" completed" JSON:STRING= 0= if E-RESPONSE throw then ;

\ A schema reply's answer: its content, one JSON object.
: READ-ANSWER ( JSON:value ^call -- )
   {: v c :}
   v c READ-OUTPUT
   c CONTENT-BUF HELD c MODEL-CALL:CONTENT-U @ SPAN:TAKE SPAN:$
   JSON:PARSE JSON:OBJECT? 0= if E-RESPONSE throw then ;

: ACCEPT-CHAT ( JSON:value ^call -- )
   {: v c :}
   v JSON:OBJECT? 0= if E-RESPONSE throw then
   v c REPLY-STATUS
   c MODEL-CALL:FORM @ MATCH reply-form
      none OF E-RESPONSE throw ENDOF
      schema OF v c READ-ANSWER ENDOF
      search OF v c READ-ANSWER ENDOF
      tools OF v false c READ-TOOLS ENDOF
      offered OF v true c READ-TOOLS ENDOF
   ;MATCH ;

: VECTORS-U ( ^call -- n ) VECTORS-BUF BUF:LEN@ BUF:BLEN>N ;

\ The vector just read is the one at idx.
: VECTOR-KEEP ( n ^call -- )
   {: idx:n c :}
   c MODEL-CALL:VECTOR-AT @ {: at:n :}
   at c idx VECTOR-OFF !
   c VECTORS-U at - c idx VECTOR-LEN ! ;

\ No vector read yet; the vectors keep the room the last reply's took.
: VECTORS-RESET ( ^call -- )
   {: c :}
   c MODEL-CALL:INPUT-COUNT @ 0 ?do 0 c i VECTOR-LEN ! loop
   c VECTORS-BUF c RESET-SCRATCH ;

\ A vector's length in bytes.
: VECTOR-BYTES ( ^call -- n ) MODEL-CALL:DIMS @ 4 * ;

\ Whether binary32 bits have an exponent field of all ones: NaN or infinity.
: NONFINITE? ( n -- bool ) $7F800000 and $7F800000 = ;


\ Grows the vectors by one vector's room, which VECTOR-AT marks, and answers
\ its address.
: VECTOR-ROOM ( ^call -- ^u8 )
   {: c :}
   c VECTORS-U c MODEL-CALL:VECTOR-AT !
   c VECTORS-BUF c VECTOR-BYTES BUF:N>BLEN BUF:GROW SPAN:$ STR:DATA ;


\ A number's text rounded once to binary32 bits (NARROW of PARSE-F32's widened
\ value is exact); one past binary32's range rounds to infinity, E-RESPONSE.
: COMPONENT-BITS ( JSON:value -- n )
   {: x :}
   x JSON:NUMBER? 0= if E-RESPONSE throw then
   x JSON:TEXT$ F64-TEXT:PARSE-F32 MATCH result
      ok OF F32:NARROW ENDOF
      err OF drop E-RESPONSE throw ENDOF
   ;MATCH
   dup NONFINITE? if E-RESPONSE throw then ;

\ Throws E-RESPONSE with the text `expected a vector of <DIMS> components,
\ found <n>`, or for base64 `expected a vector of <DIMS> components (<bytes>
\ bytes), found <n> bytes`.
: LENGTH-REJECT ( n bool ^call -- )
   {: got:n bytes:bool c :}
   REASON:OPEN REASON:EXPECTED s" a vector of " REASON:APPEND
   c MODEL-CALL:DIMS @ FMT:INT$ REASON:APPEND s"  components" REASON:APPEND
   bytes if
      s"  (" REASON:APPEND c VECTOR-BYTES FMT:INT$ REASON:APPEND
      s"  bytes)" REASON:APPEND
   then
   REASON:FOUND got FMT:INT$ REASON:APPEND
   bytes if s"  bytes" REASON:APPEND then
   E-RESPONSE REASON:STOP ;

\ Stores the next component of the vector at v; one past DIMS is only counted.
: READ-COMPONENT ( JSON:value ^u8 ^call -- )
   {: x v:^ c :}
   c MODEL-CALL:COMPONENT-COUNT @ {: idx:n :}
   idx c MODEL-CALL:DIMS @ < if x COMPONENT-BITS v idx 4 * + F32-BUF:STORE then
   idx 1+ c MODEL-CALL:COMPONENT-COUNT ! ;

\ A JSON array of DIMS numbers, each narrowed to binary32.
: READ-NUMBERS ( JSON:value ^call -- )
   {: a c :}
   a JSON:ARRAY? 0= if E-RESPONSE throw then
   0 c MODEL-CALL:COMPONENT-COUNT !
   c VECTOR-ROOM {: v:^ :}
   a [: v c READ-COMPONENT ;] JSON:EACH
   c MODEL-CALL:COMPONENT-COUNT @ {: got:n :}
   got c MODEL-CALL:DIMS @ <> if got false c LENGTH-REJECT then ;


\ Decodes the base64 text into the vector's room, answering the decoded
\ length in place of the n under it, so a catch keeps the shape.
: DECODE-VECTOR ( n str ^call -- n str ^call )
   {: s:str c :}
   drop
   s c VECTORS-BUF BUF:SPAN c MODEL-CALL:VECTOR-AT @ c VECTOR-BYTES SPAN:SUB
   BASE64:DECODE s c ;

\ Decodes the base64 text into the vector, answering its length in place of
\ the n under it, so a catch keeps the shape.
: DECODE-INTO ( n str ^VEC:vector<u8> -- n str ^VEC:vector<u8> )
   {: s:str v:^ :}
   drop
   s v BASE64:DECODE+ v VEC:BYTES STR:LEN s v ;

\ The decoded length of base64 text too long for a vector's room, counted in a
\ vector of its own; text that is not base64 is E-RESPONSE.
: OVERSIZE-LEN ( str -- n )
   {: s:str :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v :}
   0 s v [: DECODE-INTO ;] catch {: code:n :}
   code 0<> if drop drop drop v VEC:DELETE E-RESPONSE throw then
   drop drop {: len:n :}
   v VEC:DELETE
   len ;

\ The decoded length of base64 text; text that is not base64 is E-RESPONSE.
: DECODE-LENT ( str ^call -- n )
   {: s:str c :}
   0 s c [: DECODE-VECTOR ;] catch {: code:n :}
   code E-SPAN-CAPACITY = if drop drop drop s OVERSIZE-LEN exit then
   code 0<> if drop drop drop E-RESPONSE throw then
   drop drop ;

\ Base64 of DIMS little-endian binary32 values.
: READ-BASE64 ( JSON:value ^call -- )
   {: s c :}
   c VECTOR-ROOM {: v:^ :}
   s [: c DECODE-LENT ;] JSON:WITH-STRING {: got:n :}
   got c VECTOR-BYTES <> if got true c LENGTH-REJECT then
   c MODEL-CALL:DIMS @ 0 ?do
      v i 4 * + F32-BUF:LOAD NONFINITE? if E-RESPONSE throw then
   loop ;

\ An input's index: an integer below INPUT-COUNT.
: INPUT-INDEX ( JSON:value ^call -- n )
   {: x c :}
   x JSON:INTEGER? 0= if E-RESPONSE throw then
   x JSON:>N {: idx:n :}
   idx 0 < idx c MODEL-CALL:INPUT-COUNT @ >= or if E-RESPONSE throw then
   idx ;

\ An embedding: a base64 string or an array of numbers.
: READ-VECTOR ( JSON:value ^call -- )
   {: e c :}
   e JSON:STRING? if e c READ-BASE64 else e c READ-NUMBERS then ;

: COUNT-DATUM ( ^call -- )
   {: c :}
   c MODEL-CALL:DATA-COUNT @ 1+ c MODEL-CALL:DATA-COUNT ! ;

: READ-EMBED-OBJECT ( JSON:value ^call -- )
   {: o c :}
   o JSON:OBJECT? 0= if E-RESPONSE throw then
   o s" index" MEMBER c INPUT-INDEX {: idx:n :}
   c idx VECTOR-LEN @ 0<> if E-RESPONSE throw then
   o s" embedding" MEMBER c READ-VECTOR
   idx c VECTOR-KEEP
   c COUNT-DATUM ;

: READ-DATA ( JSON:value ^call -- )
   {: d c :}
   d JSON:ARRAY? 0= if E-RESPONSE throw then
   d [: c READ-EMBED-OBJECT ;] JSON:EACH ;

\ The vector of the next input.
: READ-EMBEDDING ( JSON:value ^call -- )
   {: e c :}
   c MODEL-CALL:DATA-COUNT @ {: idx:n :}
   idx c MODEL-CALL:INPUT-COUNT @ >= if E-RESPONSE throw then
   e c READ-NUMBERS
   idx c VECTOR-KEEP
   c COUNT-DATUM ;

: READ-EMBEDDINGS ( JSON:value ^call -- )
   {: a c :}
   a JSON:ARRAY? 0= if E-RESPONSE throw then
   a [: c READ-EMBEDDING ;] JSON:EACH ;

\ A usage member, when it is an object.
: EMBED-USAGE ( JSON:value -- option<JSON:value> )
   {: u :}
   u JSON:OBJECT? 0= if OPTION:NONE exit then
   u OPTION:SOME ;

\ The reply's usage object, none without one; a reply without one vector per
\ input is E-RESPONSE.
: EMBED-END ( JSON:value ^call -- option<JSON:value> )
   {: r c :}
   c MODEL-CALL:DATA-COUNT @ c MODEL-CALL:INPUT-COUNT @ <> if
      E-RESPONSE throw
   then
   r s" usage" JSON:FIND MATCH option
      none OF OPTION:NONE ENDOF
      some OF EMBED-USAGE ENDOF
   ;MATCH ;

\ An embeddings reply's vectors, and its usage object, none without one.
: ACCEPT-EMBED ( JSON:value ^call -- option<JSON:value> )
   {: r c :}
   r s" data" MEMBER c READ-DATA
   r c EMBED-END ;

: ACCEPT-OLLAMA ( JSON:value ^call -- option<JSON:value> )
   {: r c :}
   r s" embeddings" MEMBER c READ-EMBEDDINGS
   r c EMBED-END ;

: RESPONSE-ERROR ( n -- )
   {: code:n :}
   code JSON:INPUT-FAULT? if E-RESPONSE throw then
   code 0<> if code throw then ;

: PARSE-CHAT ( ^call -- )
   {: c :}
   [: c RESPONSE$ JSON:PARSE c ACCEPT-CHAT ;] catch {: code:n :}
   code RESPONSE-ERROR ;

\ A usage count: an integer, or none for null.
: USAGE-COUNT ( JSON:value -- option<n> )
   {: v :}
   v JSON:NULL? if OPTION:NONE exit then
   v JSON:INTEGER? 0= if E-RESPONSE throw then
   v JSON:>N OPTION:SOME ;

\ A count, 0 when absent.
: OR-ZERO ( option<n> -- n )
   MATCH option
      none OF 0 ENDOF
      some OF ENDOF
   ;MATCH ;

\ The count at the key of an object, such as a usage object: none when the
\ key is absent or null.
: USAGE-AT ( JSON:value str -- option<n> )
   JSON:FIND MATCH option
      none OF OPTION:NONE ENDOF
      some OF USAGE-COUNT ENDOF
   ;MATCH ;

\ The member object at the key; none when absent or not an object.
: MEMBER-OBJECT ( JSON:value str -- option<JSON:value> )
   JSON:FIND MATCH option
      none OF OPTION:NONE ENDOF
      some OF {: d :}
         d JSON:OBJECT? 0= if OPTION:NONE exit then
         d OPTION:SOME
      ENDOF
   ;MATCH ;

\ The count at the key of a member object of the usage object; none when that
\ member is absent or not an object.
: DETAIL-AT ( JSON:value str str -- option<n> )
   {: v detail:str key:str :}
   v detail MEMBER-OBJECT MATCH option
      none OF OPTION:NONE ENDOF
      some OF key USAGE-AT ENDOF
   ;MATCH ;

\ The tokens written to the prompt cache for the lifetime the key names,
\ ttl_30m_tokens or ttl_12h_tokens: none when the usage gives no
\ input_tokens_details.cache_write_tokens_details.
: TTL-AT ( JSON:value str -- option<n> )
   {: u key:str :}
   u s" input_tokens_details" MEMBER-OBJECT MATCH option
      none OF OPTION:NONE ENDOF
      some OF s" cache_write_tokens_details" key DETAIL-AT ENDOF
   ;MATCH ;

\ The reply's usage object, none when absent or not an object; marks the
\ call's usage seen when there is one.
: USAGE? ( JSON:value ^call -- option<JSON:value> )
   {: v c :}
   v s" usage" JSON:FIND MATCH option
      none OF OPTION:NONE ENDOF
      some OF {: u :}
         u JSON:OBJECT? 0= if OPTION:NONE exit then
         true c TOKENS TOKENS-SEEN !
         u OPTION:SOME
      ENDOF
   ;MATCH ;

\ A usage object's counts, in the Responses protocol's names.
: USAGE-COUNTS ( JSON:value ^call -- )
   {: u c :}
   u s" input_tokens" USAGE-AT c TOKENS TOKENS-INPUT !
   u s" output_tokens" USAGE-AT c TOKENS TOKENS-OUTPUT !
   u s" input_tokens_details" s" cached_tokens" DETAIL-AT
   c TOKENS TOKENS-CACHED !
   u s" input_tokens_details" s" cache_write_tokens" DETAIL-AT
   c TOKENS TOKENS-WRITTEN !
   u s" ttl_30m_tokens" TTL-AT c TOKENS TOKENS-WRITTEN-30M !
   u s" ttl_12h_tokens" TTL-AT c TOKENS TOKENS-WRITTEN-12H !
   u s" output_tokens_details" s" reasoning_tokens" DETAIL-AT
   c TOKENS TOKENS-REASONING ! ;

\ A chat or compaction reply's usage counts; answers whether they count an
\ input token, as every request sends one.
: ACCEPT-USAGE ( JSON:value ^call -- bool )
   {: v c :}
   v c USAGE? MATCH option
      none OF false ENDOF
      some OF c USAGE-COUNTS c TOKENS TOKENS-INPUT @ OR-ZERO 0 > ENDOF
   ;MATCH ;

\ A live reply with no usage would cost nothing, so no spending limit would
\ bound a run of them; a journal replay keeps what it recorded.
: USAGE-CHECK ( bool ^call -- )
   {: seen:bool c :}
   seen c RECEIPT RECEIPT-REPLAYED @ or if exit then
   s" no usage" E-RESPONSE REASON:THROW ;

\ An embeddings usage object's prompt_tokens.
: PROMPT-TOKENS ( JSON:value ^call -- )
   {: u c :}
   u s" prompt_tokens" USAGE-AT c TOKENS TOKENS-INPUT ! ;

\ A usage object's prompt_tokens, when an integer. It throws nothing, so the
\ walk's fault is the one thrown.
: FAULT-PROMPT ( JSON:value ^call -- )
   {: u c :}
   u s" prompt_tokens" JSON:FIND MATCH option
      none OF ENDOF
      some OF {: n :}
         n JSON:INTEGER? 0= if exit then
         n JSON:>N OPTION:SOME c TOKENS TOKENS-INPUT !
      ENDOF
   ;MATCH ;

\ The prompt_tokens of a reply the walk rejected.
: FAULT-TOKENS ( JSON:value ^call -- )
   {: v c :}
   v c USAGE? MATCH option
      none OF ENDOF
      some OF c FAULT-PROMPT ENDOF
   ;MATCH ;

\ Keeps the text a reply names; an empty one is E-RESPONSE.
: SERVED! ( str ^VEC:vector<u8> -- )
   {: s:str v:^ :}
   s STR:LEN 0= if E-RESPONSE throw then
   v 0 VEC:RESIZE
   s v VEC:APPEND ;

\ A served member: a nonempty string, or null for none.
: SERVED-STRING ( JSON:value ^VEC:vector<u8> -- )
   {: m v:^ :}
   m JSON:NULL? if exit then
   m JSON:STRING? 0= if E-RESPONSE throw then
   m [: v SERVED! ;] JSON:WITH-STRING ;

\ The reply's member key, kept in v when the reply names one.
: ACCEPT-SERVED ( JSON:value str ^VEC:vector<u8> -- )
   {: r key:str v:^ :}
   r key JSON:FIND MATCH option
      none OF ENDOF
      some OF v SERVED-STRING ENDOF
   ;MATCH ;

\ The tier the reply says served it, when it names one.
: ACCEPT-TIER ( JSON:value ^call -- )
   {: v c :}
   v s" service_tier" c SERVED-BY SERVED-BY-TIER @ ACCEPT-SERVED ;

\ The model the reply says served it, when it names one.
: ACCEPT-MODEL ( JSON:value ^call -- )
   {: v c :}
   v s" model" c SERVED-BY SERVED-BY-MODEL @ ACCEPT-SERVED ;

\ A creation time: whole seconds since the epoch, or none for null.
: CREATED-SECONDS ( JSON:value -- option<n> )
   {: v :}
   v JSON:NULL? if OPTION:NONE exit then
   v JSON:INTEGER? 0= if E-RESPONSE throw then
   v JSON:>N {: secs:n :}
   secs 0< if E-RESPONSE throw then
   secs OPTION:SOME ;

\ The reply's created_at, none when absent or null.
: CREATED-AT ( JSON:value -- option<n> )
   s" created_at" JSON:FIND MATCH option
      none OF OPTION:NONE ENDOF
      some OF CREATED-SECONDS ENDOF
   ;MATCH ;

\ The model a generation or compaction reply names, and when it says it was
\ created.
: ACCEPT-SERVED-BY ( JSON:value ^call -- )
   {: v c :}
   v c ACCEPT-MODEL
   v CREATED-AT c SERVED-BY SERVED-BY-CREATED ! ;

\ The reply's top object, with no vectors read yet; a reply that is not JSON
\ is E-RESPONSE.
: EMBED-REPLY ( ^call -- JSON:value )
   {: c :}
   c VECTORS-RESET
   0 c MODEL-CALL:DATA-COUNT !
   [: c RESPONSE$ JSON:PARSE ;] catch {: r code:n :}
   code JSON:INPUT-FAULT? if E-RESPONSE throw then
   code 0<> if code throw then
   r JSON:OBJECT? 0= if E-RESPONSE throw then
   r ;

\ The model the reply names, its vectors, and its usage object, none without
\ one.
: PARSE-EMBED ( JSON:value ^call -- option<JSON:value> )
   {: r c :}
   r c ACCEPT-MODEL
   c MODEL-CALL:EMBEDDING-KIND @ OLLAMA = if
      r c ACCEPT-OLLAMA
   else
      r c ACCEPT-EMBED
   then ;

: BEGIN-RESET ( ^call -- ^call )
   {: c :}
   \ The reply buffers keep the room the last call's reply took. They are
   \ resized before the call is started, so a resize that throws leaves the
   \ call unstarted and a later begin runs as normal.
   c CONTENT-BUF c MODEL-CALL:CONTENT-U @ c MODEL-CALL:INCOMPLETE-U @ max c RESET-SIZED
   c RESPONSE-BUF c MODEL-CALL:RESPONSE-U @ c RESET-SIZED
   c ERROR-BUF c RESET-SCRATCH
   c ERROR-CODE-BYTES c RESET-BYTES
   c CLEAR-SERVED-BY
   c RESPONSE-ID-BUF BUF:CLEAR
   0 c STREAM STREAM-FAULT !
   0 c STREAM STREAM-LAST !
   false c STREAM STREAM-DONE !
   false c STREAM STREAM-HEARD !
   0 c STREAM STREAM-OUTPUT-NS !
   OPTION:NONE c STREAM STREAM-DECODER !
   c EVENT-TYPES-BUF BUF:CLEAR
   c EVENT-TEXT-BUF BUF:CLEAR
   TASK:SELF-N c MODEL-CALL:STARTER !
   construct call-state started c MODEL-CALL:STATE !
   false c MODEL-CALL:CANCELLED !
   0 c MODEL-CALL:CONTENT-U !
   0 c MODEL-CALL:RESPONSE-U !
   0 c MODEL-CALL:INCOMPLETE-U !
   construct call-result none c MODEL-CALL:RESULT !
   OPTION:NONE c MODEL-CALL:REPLAY-KIND !
   c RESET-USAGE
   1 c RECEIPT RECEIPT-BEGUN +!
   c ;

: BEGIN-LOCKED ( ^call -- ^call )
   {: c :}
   c MODEL-CALL:STOPPED @ if E-CANCELLED throw then
   c MODEL-CALL:STATE @ MATCH call-state
      idle OF ENDOF
      prepared OF E-STATE throw ENDOF
      started OF E-STATE throw ENDOF
      landed OF E-STATE throw ENDOF
   ;MATCH
   c BEGIN-RESET ;

\ Begins a landed call's next send, as BEGIN-LOCKED begins an idle call: a
\ stop or a CANCEL since the send landed is E-CANCELLED, stored as the call's
\ outcome under the gate, so a CANCEL once it is released finds it.
: RESEND-LOCKED ( ^call -- ^call )
   {: c :}
   c MODEL-CALL:STOPPED @ c MODEL-CALL:CANCELLED @ or if
      E-CANCELLED c OUTCOME!
      E-CANCELLED throw
   then
   c MODEL-CALL:STATE @ MATCH call-state
      idle OF E-STATE throw ENDOF
      prepared OF E-STATE throw ENDOF
      started OF E-STATE throw ENDOF
      landed OF ENDOF
   ;MATCH
   c BEGIN-RESET ;

\ Runs begin under the call's gate.
: BEGIN-GATED ( ^call [ ^call -- ^call ] -- )
   {: c begin :}
   c REQUIRE-OPEN
   c MODEL-CALL:GATE @ TASK:WAIT-SEM
   [: c begin execute drop ;]
   [: c MODEL-CALL:GATE @ TASK:SIGNAL-SEM ;] finally ;

: BEGIN-CALL ( ^call -- ) [: BEGIN-LOCKED ;] BEGIN-GATED ;

\ A stopped call is E-CANCELLED before its request is checked.
: REQUIRE-GOING ( ^call -- )
   {: c :}
   c MODEL-CALL:GATE @ TASK:WAIT-SEM
   [: c MODEL-CALL:STOPPED @ ;]
   [: c MODEL-CALL:GATE @ TASK:SIGNAL-SEM ;] finally
   if E-CANCELLED throw then ;

\ Lands the call under its gate, storing no ending: the landing of a settle
\ that threw (SETTLE-CAUGHT). A run that settles lands through END-RUN.
: END-CALL ( ^call -- )
   {: c :}
   c MODEL-CALL:GATE @ TASK:WAIT-SEM
   [: construct call-state landed c MODEL-CALL:STATE ! ;]
   [: c MODEL-CALL:GATE @ TASK:SIGNAL-SEM ;] finally ;

\ Keeps the reply's response id, which a failure's log line names.
: KEEP-ID ( JSON:value ^call -- )
   {: r c :}
   r s" id" STRING-MEMBER
   [: c RESPONSE-ID-BUF REPLACE$ ;] JSON:WITH-STRING ;

\ Whether the reply's status says the response is still queued or running.
: RUNNING? ( JSON:value -- bool )
   s" status" STRING-MEMBER {: t :}
   t s" queued" JSON:STRING= t s" in_progress" JSON:STRING= or ;


\ libcurl's code n and its fixed text, then its message for the transfer in
\ parentheses when it gave one that says more.
: CURL+ ( n ^receipt -- )
   {: rc:n r :}
   rc CURL:>CODE CURL:ERROR$ {: fixed:str :}
   s"  curl " LOG:TEXT+ rc LOG:INT+
   s" : " LOG:TEXT+ fixed LOG:TEXT+
   r RECEIPT-CAUSE @ VEC:BYTES {: cause:str :}
   cause STR:LEN 0= cause fixed STR:= or if exit then
   s"  (" LOG:TEXT+ cause LOG:TEXT+ s" )" LOG:TEXT+ ;


\ The text becomes the call's reply; it may not be the reply's own. A block
\ too small for it goes before the next is taken.
: KEEP-REPLY ( str ^call -- )
   {: s:str c :}
   c RESPONSE-BUF {: buf:^ :}
   s STR:LEN buf BUF:CAP@ BUF:BLEN>N > if
      0 c MODEL-CALL:RESPONSE-U !
      buf BUF:DISPOSE
   then
   s buf REPLACE$
   s STR:LEN c MODEL-CALL:RESPONSE-U ! ;

\ The error event's error object: its error member when an object, else the
\ event.
: ERROR-AT ( JSON:value -- JSON:value )
   {: v :}
   v s" error" JSON:FIND MATCH option
      none OF v ENDOF
      some OF dup JSON:OBJECT? 0= if drop v then ENDOF
   ;MATCH ;

\ An error event fails the response as a failed status does.
: ERROR-EVENT ( JSON:value ^call -- )
   {: v c :}
   v ERROR-AT c KEEP-FAILURE {: fault:n :}
   c STREAM {: s :}
   fault s STREAM-FAULT !
   true s STREAM-DONE ! ;

\ The first event carrying the response object names its id; one whose status
\ is neither queued nor in_progress makes it the reply and ends the stream.
: RESPONSE-EVENT ( JSON:value ^call -- )
   {: v c :}
   v s" response" JSON:FIND MATCH option
      none OF exit ENDOF
      some OF ENDOF
   ;MATCH {: r :}
   r JSON:OBJECT? 0= if E-RESPONSE throw then
   c RESPONSE-ID$ STR:LEN 0= if r c KEEP-ID then
   r RUNNING? if exit then
   r JSON:TEXT$ c KEEP-REPLY
   true c STREAM STREAM-DONE ! ;

\ Appends "/" and the object's member to the key when the member is a
\ string; answers whether it was.
: KEY-PART+ ( JSON:value str ^VEC:vector<u8> -- bool )
   {: o name:str key:^ :}
   o name JSON:FIND MATCH option
      none OF false exit ENDOF
      some OF ENDOF
   ;MATCH {: m :}
   m JSON:STRING? 0= if false exit then
   s" /" key VEC:APPEND  m key JSON:APPEND-STRING  true ;

\ Appends an added event's item type to the key, and a message's phase.
: ITEM-KEY+ ( JSON:value ^VEC:vector<u8> -- )
   {: v key:^ :}
   v s" item" JSON:FIND MATCH option
      none OF exit ENDOF
      some OF ENDOF
   ;MATCH {: item :}
   item JSON:OBJECT? 0= if exit then
   item s" type" key KEY-PART+ 0= if exit then
   item s" type" JSON:GET s" message" JSON:STRING= 0= if exit then
   item s" phase" key KEY-PART+ drop ;

\ Counts the event of the type, an added output item under ITEM-KEY+'s key.
: COUNT-KEYED ( str JSON:value ^call -- )
   {: t:str v c :}
   t s" response.output_item.added" STR:= 0= if t c COUNT-EVENT exit then
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: key:^ :}
   [: t key VEC:APPEND  v key ITEM-KEY+  key VEC:BYTES c COUNT-EVENT ;]
   [: key VEC:DELETE ;] finally ;

\ One event, its data a JSON object with a string type, counted by type; the
\ call's first event starts its reply afresh, a keepalive is skipped and an
\ error event is the reply.
: READ-EVENT ( ^call str -- ^call str )
   {: c ev:str :}
   c STREAM {: s :}
   s STREAM-HEARD @ 0= if
      c RESPONSE-BUF BUF:DISPOSE
      0 c MODEL-CALL:RESPONSE-U !
      true s STREAM-HEARD !
   then
   ev JSON:PARSE {: v :}
   v TYPE-OF {: t :}
   t [: dup v c COUNT-KEYED s" response.output_" STR:STARTS-WITH? ;]
   JSON:WITH-STRING
   {: output:bool :}
   s STREAM-OUTPUT-NS @ 0= output and if
      c CALL-HANDLE CURL:PIECE-NS s STREAM-OUTPUT-NS !
   then
   t s" keepalive" JSON:STRING= if c ev exit then
   t s" error" JSON:STRING= if
      ev c KEEP-REPLY
      v c ERROR-EVENT
      c ev exit
   then
   v c RESPONSE-EVENT
   c ev ;


\ Bytes that are not UTF-8 or JSON make an unusable reply.
: READ-FAULT ( n -- n )
   {: code:n :}
   code SSE:E-UTF8 = code JSON:INPUT-FAULT? or if E-RESPONSE exit then
   code ;


\ An event the call cannot read becomes the reply, as an error event does,
\ and fails the stream E-RESPONSE; none is read once the response ended.
: EVENT ( ^call str str -- )
   {: c name:str ev:str :}
   c STREAM STREAM-DONE @ if exit then
   c ev [: READ-EVENT ;] catch {: code:n :} drop drop
   code 0= if exit then
   code READ-FAULT E-RESPONSE = if ev c KEEP-REPLY then
   code throw ;

: KEEP-CHUNK ( ^call -- )
   {: c :}
   c CHUNK-BUF BUF:SPAN$ c RESPONSE-BUF BUF:APPEND-SPAN ;

: FEED-EVENTS ( SSE:decoder ^call -- SSE:decoder ^call )
   {: d:SSE:decoder c :}
   d c CHUNK-BUF BUFFER$ c [: EVENT ;] SSE:FEED
   d c ;


\ The chunk is the reply until the first event, so a 200 that is no event
\ stream is, and so is one whose event the decoder rejects as not UTF-8.
: FEED-CHUNK ( SSE:decoder ^call -- )
   {: d:SSE:decoder c :}
   c STREAM {: s :}
   s STREAM-DONE @ if exit then
   s STREAM-HEARD @ 0= if c KEEP-CHUNK then
   d c [: FEED-EVENTS ;] catch {: code:n :} 2drop
   code 0= if exit then
   code SSE:E-UTF8 = if c CHUNK-BUF BUFFER$ c KEEP-REPLY then
   code throw ;


ENUM receive-step
   heading head-waiting reading waiting dropping drop-waiting
   parked parked-heading parked-dropping ended lost
;ENUM
\ What a take answers; finished: a chat's response ended before its
\ transfer did.
ENUM answer fed spoiled finished done ;ENUM
\ What SERVE's takes answer: none while the armed read holds nothing yet.
ENUM poll none fed spoiled finished done ;ENUM
\ What a chat's or an embedding's first take answers: as poll, with the
\ transfer's end told apart as answered, a response that has a head, or failed.
ENUM head-poll none fed spoiled finished answered failed ;ENUM

\ Records how the transfer ended: its status, libcurl code and fault, a code
\ just caught, kept with its text, or 0.
: KEEP-ENDING ( CURL:http-status n n ^call -- )
   {: status:CURL:http-status rc:n fault:n c :}
   c RECEIPT {: r :}
   status r RECEIPT-STATUS !
   rc r RECEIPT-CODE !
   fault r RECEIPT-FAULT !
   fault c FAULT-TEXT-BUF CAUGHT-TEXT! ;


\ The response buffer's room past the bytes received: an embed, count or
\ compaction read lands there, and appending it from where it lies adds it to
\ them.
: REPLY-ROOM ( ^call -- str )
   RESPONSE-BUF {: buf:^ :}
   buf HELD buf BUF:LEN@ BUF:BLEN>N SPAN:SKIP SPAN:$ ;


\ Room for the next read of an embed, count or compaction reply; a fault spoils
\ the reply.
: MAKE-ROOM ( ^call -- answer )
   {: c :}
   c [: GROW-REPLY ;] catch {: fault:n :} drop
   fault 0= if construct answer fed exit then
   0 CURL:>HTTP-STATUS 0 fault c KEEP-ENDING
   construct answer spoiled ;


\ Empties the chunk and makes its room n bytes, unless memory is too short to
\ move it: a read then lands in the room it has.
: CHUNK-ROOM! ( n ^call -- )
   CHUNK-BUF {: room:n buf:^ :}
   buf BUF:CLEAR
   buf BUF:CAP@ BUF:BLEN>N room = if exit then
   [: buf room BUF:N>BLEN BUF:RESIZE ;] catch {: code:n :}
   code 0<> code E-MEM-MAP <> and if code throw then ;

: NARROW-CHUNK ( ^call -- ) CHUNK-BYTES swap CHUNK-ROOM! ;

: CLEAR-REPLY ( ^call -- answer )
   {: c :}
   0 CURL:>HTTP-STATUS 0 0 c KEEP-ENDING
   c RESPONSE-BUF BUF:CLEAR
   c MODEL-CALL:KIND @ MATCH call-kind
      chat OF c NARROW-CHUNK construct answer fed ENDOF
      embed OF c MAKE-ROOM ENDOF
      tally OF c MAKE-ROOM ENDOF
      compaction OF c MAKE-ROOM ENDOF
   ;MATCH ;


\ The next read's room, by the n bytes the last one brought: one that filled
\ the chunk left more of the reply to read, and one CHUNK-BYTES holds did not.
: FIT-CHUNK ( n ^call -- )
   {: got:n c :}
   got c CHUNK-BUF BUF:CAP@ BUF:BLEN>N < 0= if CHUNK-MOST c CHUNK-ROOM! exit then
   got CHUNK-BYTES <= if c NARROW-CHUNK then ;

\ A 200 chunk feeds the decoder; any other is kept as the reply. A chunk that
\ ends the response with a terminal event answers finished.
: CHAT-CHUNK ( CURL:http-status n ^call -- answer )
   {: status:CURL:http-status got:n c :}
   c CHUNK-BUF HELD SPAN:$ STR:DATA {: room:^ :}
   c STREAM STREAM-DECODER @ MATCH option
      none OF E-STATE throw ENDOF
      some OF ENDOF
   ;MATCH {: d:SSE:decoder :}
   c CHUNK-BUF BUF:CLEAR
   room got BUF:N>BLEN c CHUNK-BUF BUF:APPEND-SPAN
   status CURL:HTTP-STATUS>N 200 = if
      [: d c FEED-CHUNK  got c FIT-CHUNK ;] catch
   else
      [: c KEEP-CHUNK ;] catch
   then {: fault:n :}
   fault 0= if
      c STREAM STREAM-DONE @ 0= if construct answer fed exit then
      status 0 0 c KEEP-ENDING
      construct answer finished exit
   then
   status 0 fault READ-FAULT c KEEP-ENDING
   construct answer spoiled ;


: EMBED-CHUNK ( n ^call -- answer )
   {: got:n c :}
   c REPLY-ROOM STR:DATA {: room:^ :}
   room got BUF:N>BLEN c RESPONSE-BUF BUF:APPEND-SPAN
   c MAKE-ROOM ;


: KEEP-CAUSE ( str ^receipt -- )
   RECEIPT-CAUSE @ {: s:str v:^ :}
   v 0 VEC:RESIZE
   s v VEC:APPEND ;

: KEEP-CONNECTION ( CURL:handle ^receipt -- )
   {: h:CURL:handle r :}
   h CURL:CONNECTION-ID r RECEIPT-CONNECTION !
   h CURL:CONNECTS r RECEIPT-CONNECTS !
   h CURL:SENT r RECEIPT-SENT-BYTES !
   h CURL:UPLOADED r RECEIPT-UPLOADED !
   h CURL:RESPONSE-STATUS r RECEIPT-RESPONSE-STATUS !
   h CURL:HTTP-VERSION r RECEIPT-VERSION !
   h CURL:RECEIVED r RECEIPT-RECEIVED !
   h CURL:FIRST-BYTE-US r RECEIPT-FIRST-BYTE !
   h CURL:OS-ERRNO r RECEIPT-OS-ERRNO !
   h CURL:CAUSE$ r KEEP-CAUSE ;

\ Keeps when the transfer ended and the connection it used, read before the
\ handle is cleaned up.
: TRANSFER-ENDED ( ^call -- )
   {: c :}
   c CALL-HANDLE CURL:ENDED-NS c LEDGER LEDGER-ENDED-NS !
   c CALL-HANDLE c RECEIPT KEEP-CONNECTION ;
\ A send or receive that faulted before CURL answered the transfer's end
\ ends the call at the fault.
: ENDED-NOW ( ^call -- ) TIME:MONO-NS swap LEDGER LEDGER-ENDED-NS ! ;


: RESPONSE-TAKEN ( CURL:http-status ^call -- )
   {: status:CURL:http-status c :}
   status 0 0 c KEEP-ENDING c TRANSFER-ENDED ;

\ A running transfer a pending halt gave up is answered failed CURL-ABORTED:
\ the halt cuts the call as CANCEL-LOCKED does, so it lands E-CANCELLED as a
\ CANCELled one does. A failure with any other code keeps it, a halt pending
\ or not; a CURL-ABORTED one taken just before a halt came lands cut, as if
\ the halt had come first.
: HALT-CUT ( CURL:code ^call -- )
   {: code:CURL:code c :}
   TASK:HALT-PENDING? 0= if exit then
   code CURL:CODE>N CURL-ABORTED <> if exit then
   c MODEL-CALL:GATE @ TASK:WAIT-SEM
   [: true c MODEL-CALL:CANCELLED !
      OPTION:NONE c MODEL-CALL:TRANSPORT ! ;]
   [: c MODEL-CALL:GATE @ TASK:SIGNAL-SEM ;] finally ;

: FAILURE-TAKEN ( CURL:code ^call -- )
   {: code:CURL:code c :}
   code c HALT-CUT
   0 CURL:>HTTP-STATUS code CURL:CODE>N 0 c KEEP-ENDING c TRANSFER-ENDED ;

: CHUNK-FED ( CURL:http-status n ^call -- answer )
   {: status:CURL:http-status got:n c :}
   c MODEL-CALL:KIND @ MATCH call-kind
      chat OF status got c CHAT-CHUNK ENDOF
      embed OF got c EMBED-CHUNK ENDOF
      tally OF got c EMBED-CHUNK ENDOF
      compaction OF got c EMBED-CHUNK ENDOF
   ;MATCH ;

: TAKE-WAIT ( ^call -- answer )
   {: c :}
   c CALL-HANDLE CURL:NEXT-TAKE MATCH CURL:chunk-result
      chunk OF LEN>N c CHUNK-FED ENDOF
      response OF c RESPONSE-TAKEN construct answer done ENDOF
      failed OF c FAILURE-TAKEN construct answer done ENDOF
   ;MATCH ;

\ As TAKE-WAIT for a WINDOWED? call's first take.
: TAKE-HEAD-WAIT ( ^call -- head-poll )
   {: c :}
   c CALL-HANDLE CURL:NEXT-TAKE MATCH CURL:chunk-result
      chunk OF LEN>N c CHUNK-FED MATCH answer
            fed OF construct head-poll fed ENDOF
            spoiled OF construct head-poll spoiled ENDOF
            done OF E-STATE throw ENDOF
            finished OF construct head-poll finished ENDOF
         ;MATCH
      ENDOF
      response OF c RESPONSE-TAKEN construct head-poll answered ENDOF
      failed OF c FAILURE-TAKEN construct head-poll failed ENDOF
   ;MATCH ;


\ The receipt keeps the ending the take that spoiled or finished the reply
\ kept, however the drained transfer ends.
: DISCARD-WAIT ( ^call -- answer )
   {: c :}
   c CALL-HANDLE CURL:NEXT-TAKE MATCH CURL:chunk-result
      chunk OF 2drop construct answer fed ENDOF
      response OF drop c TRANSFER-ENDED construct answer done ENDOF
      failed OF drop c TRANSFER-ENDED construct answer done ENDOF
   ;MATCH ;


: POLLED ( answer -- poll )
   MATCH answer
      fed OF construct poll fed ENDOF
      spoiled OF construct poll spoiled ENDOF
      finished OF construct poll finished ENDOF
      done OF construct poll done ENDOF
   ;MATCH ;


\ As TAKE-WAIT, but answers none at once while the armed read holds nothing.
: TAKE ( ^call -- poll )
   {: c :}
   c CALL-HANDLE CURL:NEXT-READY? 0= if construct poll none exit then
   c TAKE-WAIT POLLED ;


\ As DISCARD-WAIT, but answers none at once while the armed read holds
\ nothing.
: DISCARD ( ^call -- poll )
   {: c :}
   c CALL-HANDLE CURL:NEXT-READY? 0= if construct poll none exit then
   c DISCARD-WAIT POLLED ;


\ As TAKE-HEAD-WAIT, but answers none at once while the armed read holds
\ nothing.
: TAKE-HEAD ( ^call -- head-poll )
   {: c :}
   c CALL-HANDLE CURL:NEXT-READY? 0= if construct head-poll none exit then
   c TAKE-HEAD-WAIT ;


: RATE-HEADER? ( str -- bool )
   {: line:str :}
   s" x-ratelimit-" {: prefix:str :}
   line STR:LEN prefix STR:LEN < if false exit then
   line 0 prefix STR:LEN STR:SLICE prefix STR:=CI ;

\ Writes the line if it is an x-ratelimit-* one, after a comma unless it is
\ the first; written counts those written before it.
: RATE-LINE+ ( n str -- n )
   {: written:n line:str :}
   line RATE-HEADER? 0= if written exit then
   written 0= if s"  " else s" , " then LOG:TEXT+ line LOG:TEXT+
   written 1+ ;

: RATE-LINES+ ( str -- )
   {: head:str :}
   0 0 begin {: written:n at:n :}
      head STR:LF at STR:SPLIT-NEXT {: line:str next:n more:bool :}
      more 0= if exit then
      written line STR:TRIM RATE-LINE+ next
   again ;

\ The debug line of a WINDOWED? call's reply head: its x-ratelimit-* headers.
: HEAD-REPORT ( str ^call -- )
   {: head:str c :}
   LOG:DEBUG s" model" LOG:LINE
   c NOTE$ {: note:str :}
   note STR:LEN 0<> if note LOG:TEXT+ s" : " LOG:TEXT+ then
   s" head" LOG:TEXT+
   head RATE-LINES+
   LOG:;LINE ;

\ Writes a meter's limit, unless it is -1, and its unit; written counts the
\ limits written before it.
: LIMIT+ ( n n str -- n )
   {: written:n limit:n unit:str :}
   limit 0< if written exit then
   written 0= if s"  " else s" , " then LOG:TEXT+
   limit LOG:INT+ s"  " LOG:TEXT+ unit LOG:TEXT+
   written 1+ ;

\ The line of a window whose limits are new: requests, tokens and project
\ tokens, -1 for one never reported.
: WINDOW-REPORT ( n n n ^call -- )
   {: requests:n tokens:n project:n c :}
   LOG:INFO s" model" LOG:LINE
   s" window " LOG:TEXT+ c SENT-MODEL$ LOG:TEXT+
   c SENT-TIER$ {: tier:str :}
   tier STR:LEN 0<> if s"  " LOG:TEXT+ tier LOG:TEXT+ then
   s" : limit" LOG:TEXT+
   0 tokens s" tokens" LIMIT+ requests s" requests" LIMIT+
   project s" project tokens" LIMIT+ drop
   LOG:;LINE ;

: HEAD-READ ( str ^call -- )
   {: head:str c :}
   head c HEAD-REPORT
   head s" x-ratelimit-limit-requests" s" x-ratelimit-remaining-requests"
   s" x-ratelimit-reset-requests" GAUGE-OF
   head s" x-ratelimit-limit-tokens" s" x-ratelimit-remaining-tokens"
   s" x-ratelimit-reset-tokens" GAUGE-OF
   head s" x-ratelimit-limit-project-tokens"
   s" x-ratelimit-remaining-project-tokens"
   s" x-ratelimit-reset-project-tokens" GAUGE-OF
   {: rq:gauge tk:gauge pj:gauge :}
   rq READ? tk READ? or pj READ? or 0= if exit then
   rq tk pj c WINDOW-KEY$ TIME:MONO-NS WINDOW-TAKE
   {: requests:n tokens:n project:n changed:bool :}
   changed if requests tokens project c WINDOW-REPORT then ;

\ Reads a WINDOWED? send's reply head, at its first chunk or response, into its
\ debug line and its window, then gives back the charge the provider counted.
: READ-HEAD ( ^call -- )
   {: c :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: v :}
   [: c CALL-HANDLE v CURL:HEADERS v VEC:BYTES c HEAD-READ ;]
   [: v VEC:DELETE ;] finally
   c UNCHARGE ;


: REARM ( ^call -- )
   {: c :}
   c CALL-HANDLE
   c MODEL-CALL:KIND @ MATCH call-kind
      chat OF c CHUNK-BUF HELD SPAN:$ ENDOF
      embed OF c REPLY-ROOM ENDOF
      tally OF c REPLY-ROOM ENDOF
      compaction OF c REPLY-ROOM ENDOF
   ;MATCH dup STR:DATA swap STR:LEN >LEN CURL:NEXT-ARM ;


\ Every kind drains into the chunk buffer, so the bytes of a dropped embed,
\ count or compaction reply stay as they arrived.
: REARM-DROP ( ^call -- )
   {: c :}
   c CALL-HANDLE c CHUNK-BUF HELD SPAN:$ dup STR:DATA swap STR:LEN >LEN
   CURL:NEXT-ARM ;


: DROP-REPLY ( ^call -- )
   {: c :}
   c CALL-HANDLE CURL:CANCEL
   c REARM-DROP ;


\ An input the state cannot receive.
: LOST ( ^call -- ) drop E-STATE throw ;


: HEAD-REARM ( ^call -- ) dup READ-HEAD REARM ;
: HEAD-DROP ( ^call -- ) dup READ-HEAD DROP-REPLY ;


\ How SERVE and AWAIT resume a fed first read: at a WINDOWED? call's head.
: FED-REST ( ^call -- receive-rest )
   MODEL-CALL:KIND @ MATCH call-kind
      chat OF construct receive-rest heading ENDOF
      embed OF construct receive-rest heading ENDOF
      tally OF construct receive-rest reading ENDOF
      compaction OF construct receive-rest reading ENDOF
   ;MATCH ;


\ Arms a started transfer's first read and keeps how SERVE and AWAIT resume it:
\ a reply the call cannot hold is dropped and drained.
: ARM ( ^call -- )
   {: c :}
   c CLEAR-REPLY MATCH answer
      fed OF c REARM c FED-REST ENDOF
      spoiled OF c DROP-REPLY construct receive-rest dropping ENDOF
      finished OF E-STATE throw ENDOF
      done OF E-STATE throw ENDOF
   ;MATCH c MODEL-CALL:RECEIVE ! ;


\ Keeps where SERVE or AWAIT resumes a parked transfer.
: PARK ( ^call -- )
   construct receive-rest reading swap MODEL-CALL:RECEIVE ! ;
: PARK-HEAD ( ^call -- )
   construct receive-rest heading swap MODEL-CALL:RECEIVE ! ;
: PARK-DROP ( ^call -- )
   construct receive-rest dropping swap MODEL-CALL:RECEIVE ! ;


\ Ending before the response with no event means no event stream: E-RESPONSE.
: STREAM-CHECK ( ^call -- ^call )
   {: c :}
   c STREAM {: s :}
   s STREAM-DONE @ 0= if
      s STREAM-HEARD @ if E-TRANSPORT throw then
      E-RESPONSE throw
   then
   s STREAM-FAULT @ 0<> if s STREAM-FAULT @ throw then
   c ;

\ Whether the output item is a web search call; an item of no string type
\ is not, and is left to ACCEPT-CHAT.
: SEARCH-ITEM? ( JSON:value -- bool )
   {: v :}
   v JSON:OBJECT? 0= if false exit then
   v s" type" JSON:FIND MATCH option
      none OF false ENDOF
      some OF s" web_search_call" JSON:STRING= ENDOF
   ;MATCH ;

\ The web search calls in the reply's output, none when it holds no output
\ array. It throws nothing, so a reply that fails, or ends incomplete, after
\ its searches still counts them.
: SEARCH-COUNT ( JSON:value -- option<n> )
   {: v :}
   v JSON:OBJECT? 0= if OPTION:NONE exit then
   v s" output" JSON:FIND MATCH option
      none OF OPTION:NONE ENDOF
      some OF {: out :}
         out JSON:ARRAY? 0= if OPTION:NONE exit then
         0 out [: SEARCH-ITEM? if 1+ then ;] JSON:EACH OPTION:SOME
      ENDOF
   ;MATCH ;

\ A WEB-SEARCH! call's count of its reply's web search calls.
: ACCEPT-SEARCHES ( JSON:value ^call -- )
   {: v c :}
   c SEARCHED? 0= if exit then
   v SEARCH-COUNT c TOKENS TOKENS-SEARCHES ! ;

\ Reads a chat reply's usage, web searches, service tier, model, creation time
\ and content.
: READ-CHAT ( ^call -- )
   {: c :}
   c RESPONSE$ JSON:PARSE {: v :}
   v c ACCEPT-USAGE {: seen:bool :}
   v c ACCEPT-SEARCHES
   v c ACCEPT-TIER
   v c ACCEPT-SERVED-BY
   v c ACCEPT-CHAT
   seen c USAGE-CHECK ;

: CHAT-PARSE ( ^call -- ^call )
   {: c :}
   [: c READ-CHAT ;] catch {: code:n :}
   c TOKENS TOKENS-INPUT @ OR-ZERO c MODEL-CALL:INPUT-TOKENS !
   c TOKENS TOKENS-CACHED @ OR-ZERO c MODEL-CALL:CACHED-TOKENS !
   c TOKENS TOKENS-OUTPUT @ OR-ZERO c MODEL-CALL:OUTPUT-TOKENS !
   c TOKENS TOKENS-REASONING @ OR-ZERO c MODEL-CALL:REASONING-TOKENS !
   code RESPONSE-ERROR
   c ;

\ Reads an embed reply's vectors and usage.
: EMBED-PARSE ( ^call -- ^call )
   {: c :}
   c EMBED-REPLY {: r :}
   [: r c PARSE-EMBED ;] catch {: usage walk:n :}
   walk 0<> if r c FAULT-TOKENS walk throw then
   usage MATCH option
      none OF ENDOF
      some OF
         true c TOKENS TOKENS-SEEN !
         c PROMPT-TOKENS
      ENDOF
   ;MATCH
   c ;

\ A count reply's input_tokens, at its top level: an integer.
: ACCEPT-COUNT ( ^call -- )
   {: c :}
   c RESPONSE$ JSON:PARSE s" input_tokens" USAGE-AT MATCH option
      none OF E-RESPONSE throw ENDOF
      some OF c MODEL-CALL:COUNTED ! ENDOF
   ;MATCH ;

\ Reads a count reply's input tokens into COUNTED.
: COUNT-PARSE ( ^call -- ^call )
   {: c :}
   c [: dup ACCEPT-COUNT ;] catch {: code:n :} drop
   code RESPONSE-ERROR
   c ;

\ The reply's output array; E-RESPONSE unless the reply is an object with
\ one.
: WINDOW-ITEMS ( JSON:value -- JSON:value )
   {: v :}
   v JSON:OBJECT? 0= if E-RESPONSE throw then
   v s" output" ARRAY-MEMBER ;

\ The item, an object, in place of the one before it; else E-RESPONSE.
: LAST-ITEM ( option<JSON:value> JSON:value -- option<JSON:value> )
   {: prev v :}
   v JSON:OBJECT? 0= if E-RESPONSE throw then
   v OPTION:SOME ;

\ Whether the item is a compaction item; E-RESPONSE unless its type is a
\ string.
: COMPACTION? ( JSON:value -- bool )
   s" type" STRING-MEMBER s" compaction" JSON:STRING= ;

\ A compaction reply's output is a nonempty array of objects, the last a
\ compaction item; else E-RESPONSE.
: CHECK-WINDOW ( JSON:value -- )
   {: items :}
   OPTION:NONE items [: LAST-ITEM ;] JSON:EACH
   MATCH option
      none OF E-RESPONSE throw ENDOF
      some OF COMPACTION? 0= if E-RESPONSE throw then ENDOF
   ;MATCH ;

\ Replaces the finished input with the reply's window: its output items, in
\ order, and no parts; the input is broken until the window is whole. The
\ journal input the put gets is of the input replaced, so it is built first.
: TAKE-WINDOW ( JSON:value ^call -- )
   {: items c :}
   c MODEL-CALL:JOURNAL-READY @ if c JOURNAL-HOLD then
   construct input-state broken c MODEL-CALL:CHAT-INPUT !
   c EMPTY-INPUT
   \ ITEM-JOIN writes ITEMS-BUF, so the response text the items borrow stays.
   items [: JSON:TEXT$ c ITEM-JOIN ;] JSON:EACH
   construct input-state finished c MODEL-CALL:CHAT-INPUT ! ;

\ A compaction reply, checked before the input changes: its usage, served
\ tier, model and creation time, then its window as the call's input.
: ACCEPT-COMPACT ( ^call -- )
   {: c :}
   c RESPONSE$ JSON:PARSE {: v :}
   v c ACCEPT-USAGE {: seen:bool :}
   v c ACCEPT-TIER
   v c ACCEPT-SERVED-BY
   v WINDOW-ITEMS {: items :}
   items CHECK-WINDOW
   seen c USAGE-CHECK
   items c TAKE-WINDOW
   c TOKENS TOKENS-INPUT @ OR-ZERO c MODEL-CALL:INPUT-TOKENS !
   c TOKENS TOKENS-CACHED @ OR-ZERO c MODEL-CALL:CACHED-TOKENS !
   c TOKENS TOKENS-OUTPUT @ OR-ZERO c MODEL-CALL:OUTPUT-TOKENS !
   c TOKENS TOKENS-REASONING @ OR-ZERO c MODEL-CALL:REASONING-TOKENS ! ;

\ Reads a compaction reply into the call's input and usage.
: COMPACT-PARSE ( ^call -- ^call )
   {: c :}
   c [: dup ACCEPT-COMPACT ;] catch {: code:n :} drop
   code RESPONSE-ERROR
   c ;

: JOURNAL-GET? ( ^call -- bool )
   {: c :}
   c JOURNAL-RECORD-BYTES c RESET-BYTES
   c MODEL-CALL:JOURNAL-CONTEXT @ c JOURNAL-INPUT-SPAN$
   c JOURNAL-RECORD-BYTES c MODEL-CALL:JOURNAL-GET @ execute ;

: JOURNAL-STRING-BUF ( JSON:value str ^n ^call -- )
   {: rec key:str buf:^ c :}
   rec key STRING-MEMBER {: f :}
   buf f JSON:TEXT$ STR:LEN c RESET-SIZED
   f [: buf REPLACE$ ;] JSON:WITH-STRING ;

: JOURNAL-RESPONSE ( JSON:value ^call -- )
   {: rec c :}
   rec s" response" STRING-MEMBER
   [: c KEEP-REPLY ;] JSON:WITH-STRING ;

: JOURNAL-ORIGIN ( JSON:value -- )
   s" origin" OBJECT-MEMBER
   s" kind" STRING-MEMBER
   s" " JSON:STRING= if E-RESPONSE throw then ;

\ The recorded call id a journal record carries, 0 when it has none.
: JOURNAL-CALL-ID ( JSON:value -- n )
   s" call_id" JSON:FIND MATCH option
     none OF 0 ENDOF
     some OF {: id :}
        id JSON:INTEGER? 0= if E-RESPONSE throw then
        id JSON:>N
     ENDOF
   ;MATCH ;

\ The fault a journaled rejection records, 0 for a reply.
: JOURNAL-REJECTION-FAULT ( JSON:value -- n )
   s" rejection" JSON:FIND MATCH option
     none OF 0 ENDOF
     some OF {: r :}
        r JSON:STRING? 0= if E-RESPONSE throw then
        r s" capacity" JSON:STRING= if E-CAPACITY exit then
        r s" incomplete" JSON:STRING= if E-INCOMPLETE exit then
        E-RESPONSE throw
     ENDOF
   ;MATCH ;

: JOURNAL-RESTORE ( ^call -- )
   {: c :}
   0 c MODEL-CALL:HTTP-STATUS !
   c JOURNAL-RECORD$ JSON:PARSE {: rec :}
   rec JSON:OBJECT? 0= if E-RESPONSE throw then
   rec JOURNAL-REJECTION-FAULT {: rejection:n :}
   rejection 0<> if rejection throw then
   rec JOURNAL-ORIGIN
   rec s" configuration" OBJECT-MEMBER {: config :}
   c MODEL-CALL:KIND @ MATCH call-kind
      chat OF c GEN-CONFIG-BYTES ENDOF
      embed OF c EMBED-CONFIG-BYTES ENDOF
      tally OF c GEN-CONFIG-BYTES ENDOF
      compaction OF c GEN-CONFIG-BYTES ENDOF
   ;MATCH {: v:^ :}
   v 0 VEC:RESIZE  config JSON:TEXT$ v VEC:APPEND
   rec c JOURNAL-RESPONSE
   rec s" content" c REPLAY-CONTENT-BUF c JOURNAL-STRING-BUF
   c MODEL-CALL:KIND @ MATCH call-kind
      chat OF
         c PARSE-CHAT
         c CONTENT-BUF HELD c MODEL-CALL:CONTENT-U @ SPAN:TAKE SPAN:$
         c REPLAY-CONTENT$ STR:= 0= if E-RESPONSE throw then
      ENDOF
      embed OF
         c REPLAY-CONTENT$ STR:LEN 0<> if E-RESPONSE throw then
         c EMBED-REPLY c PARSE-EMBED {: usage :}
      ENDOF
      tally OF
         c REPLAY-CONTENT$ STR:LEN 0<> if E-RESPONSE throw then
         c COUNT-PARSE drop
      ENDOF
      compaction OF
         c REPLAY-CONTENT$ STR:LEN 0<> if E-RESPONSE throw then
         c COMPACT-PARSE drop
      ENDOF
   ;MATCH
   rec JOURNAL-CALL-ID c LEDGER LEDGER-CALL-ID !
   c MODEL-CALL:KIND @ OPTION:SOME c MODEL-CALL:REPLAY-KIND ! ;

\ An integer member, null for none.
: COUNT-FIELD ( ^JSON:writer str option<n> -- ^JSON:writer )
   MATCH option
      none OF JSON:WRITE-FIELD-NULL ENDOF
      some OF JSON:WRITE-FIELD-INT ENDOF
   ;MATCH ;

\ A served member's text, null for none.
: SERVED-FIELD ( ^JSON:writer str ^VEC:vector<u8> -- ^JSON:writer )
   VEC:BYTES {: key:str s:str :}
   key s STR:LEN 0<> if s JSON:WRITE-FIELD-S
   else JSON:WRITE-FIELD-NULL then ;

\ The tokens written to the prompt cache for 30 minutes and for 12 hours.
: LIFETIME-FIELDS ( ^JSON:writer ^call -- ^JSON:writer )
   TOKENS {: t :}
   JSON:WRITE-COMMA s" cache_write_30m_tokens"
   t TOKENS-WRITTEN-30M @ COUNT-FIELD
   JSON:WRITE-COMMA s" cache_write_12h_tokens"
   t TOKENS-WRITTEN-12H @ COUNT-FIELD ;

\ The call's kind, configured model and usage counts, when the reply carried
\ usage.
: USAGE-FIELD ( ^JSON:writer ^call -- ^JSON:writer )
   {: c :}
   c TOKENS TOKENS-SEEN @ 0= if exit then
   JSON:WRITE-COMMA s" usage" JSON:WRITE-KEY
   JSON:WRITE-OBJECT-START
   s" kind" c MODEL-CALL:KIND @ MATCH call-kind
      chat OF s" generation" ENDOF
      embed OF s" embedding" ENDOF
      tally OF s" input_tokens" ENDOF
      compaction OF s" compaction" ENDOF
   ;MATCH JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA s" model" c SENT-MODEL$ JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA s" input_tokens" c TOKENS TOKENS-INPUT @ COUNT-FIELD
   JSON:WRITE-COMMA s" cached_tokens" c TOKENS TOKENS-CACHED @ COUNT-FIELD
   JSON:WRITE-COMMA s" cache_write_tokens" c TOKENS TOKENS-WRITTEN @ COUNT-FIELD
   c LIFETIME-FIELDS
   JSON:WRITE-COMMA s" output_tokens" c TOKENS TOKENS-OUTPUT @ COUNT-FIELD
   JSON:WRITE-COMMA s" reasoning_tokens" c TOKENS TOKENS-REASONING @ COUNT-FIELD
   JSON:WRITE-OBJECT-END ;

\ Opens in v, emptied, the journal record with the call's configuration.
: RECORD-OPEN ( ^VEC:vector<u8> ^call -- ^JSON:writer )
   {: v:^ c :}
   c MODEL-CALL:KIND @ {: k:call-kind :}
   k GENERATES? if k SHAPED? c BUILD-GEN-CONFIG else c BUILD-EMBED-CONFIG then
   c WRITER v JSON:OPEN drop
   c WRITER JSON:WRITE-OBJECT-START
   s" configuration" c MODEL-CALL:KIND @ MATCH call-kind
      chat OF c GEN-CONFIG$ ENDOF
      embed OF c EMBED-CONFIG$ ENDOF
      tally OF c GEN-CONFIG$ ENDOF
      compaction OF c GEN-CONFIG$ ENDOF
   ;MATCH JSON:WRITE-FIELD-RAW ;

\ The send's recorded call id, a member the record lacks where it is 0.
: CALL-ID-FIELD ( ^JSON:writer n -- ^JSON:writer )
   {: id:n :}
   id 0<> if JSON:WRITE-COMMA s" call_id" id JSON:WRITE-FIELD-INT then ;

\ Writes in v a served send's journal record.
: JOURNAL-RECORD ( n ^VEC:vector<u8> ^call -- )
   {: id:n v:^ c :}
   v c RECORD-OPEN
   JSON:WRITE-COMMA s" content" c MODEL-CALL:KIND @ MATCH call-kind
      chat OF c CONTENT-BUF HELD c MODEL-CALL:CONTENT-U @ SPAN:TAKE SPAN:$ ENDOF
      embed OF s" " ENDOF
      tally OF s" " ENDOF
      compaction OF s" " ENDOF
   ;MATCH JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA s" response" c RESPONSE$ JSON:WRITE-FIELD-S
   c USAGE-FIELD
   id CALL-ID-FIELD
   JSON:WRITE-COMMA s" origin" JSON:WRITE-KEY
   JSON:WRITE-OBJECT-START
   s" kind" s" live" JSON:WRITE-FIELD-S
   JSON:WRITE-OBJECT-END
   JSON:WRITE-OBJECT-END drop
   c WRITER JSON:CLOSE ;

\ A nonzero count, else none.
: NONZERO ( n -- option<n> ) dup 0<> if OPTION:SOME else drop OPTION:NONE then ;

: BACKEND$ ( ^call -- str )
   {: c :}
   c MODEL-CALL:KIND @ MATCH call-kind
      chat OF s" openai" ENDOF
      embed OF
         c MODEL-CALL:EMBEDDING-KIND @ OLLAMA =
         if s" ollama" else s" openai" then
      ENDOF
      tally OF s" openai" ENDOF
      compaction OF s" openai" ENDOF
   ;MATCH ;


: HASH-MORE ( str ^u8 -- ) {: s:str w :} w s SHA256-FEED ;

\ The sha256 hex of the model, system text, schema or tools and, on a
\ WEB-SEARCH! call, the hosted search tool, which every generation request of
\ a purpose starts with, NUL-separated.
: PREFIX-HASH$ ( ^call -- str )
   {: c :}
   c HASH-WORK {: w :}
   w SHA256-BEGIN
   w c GEN$ SHA256-FEED
   w s\" \x00" SHA256-FEED
   c SYSTEM$ STR:LEN 0<> if
      c SYSTEM$ JSON:WRITTEN [: w HASH-MORE ;] JSON:WITH-STRING
   then
   w s\" \x00" SHA256-FEED
   w c FORM$ SHA256-FEED
   c SEARCHED? if w s\" \x00web_search" SHA256-FEED then
   w w SHA256-CTX-BYTES + SHA256-END
   w SHA256-CTX-BYTES + w SHA256-CTX-BYTES + 32 + SHA256>HEX
   w SHA256-CTX-BYTES + 32 + 64 >str ;

\ The landed send's fault, E-CANCELLED for a cut, 0 for none.
: SEND-FAULT ( ^ledger -- n )
   {: l :}
   l LEDGER-CANCELLED @ if E-CANCELLED exit then
   l LEDGER-CODE @ ;

\ Whether the landed send is a WARM! call's whose reply its output limit cut.
: WARMED? ( ^call -- bool )
   {: c :}
   c LEDGER {: l :}
   l LEDGER-WARM @ 0= l LEDGER-CANCELLED @ or if false exit then
   l LEDGER-CODE @ E-INCOMPLETE <> if false exit then
   c CONTENT-BUF HELD c MODEL-CALL:INCOMPLETE-U @ SPAN:TAKE SPAN:$
   s" max_output_tokens" STR:= ;

\ The landed send's outcome: ok, cancelled, warm for WARMED?,
\ tier_unavailable for E-TIER, else failed.
: OUTCOME$ ( ^call -- str )
   {: c :}
   c LEDGER {: l :}
   l LEDGER-CANCELLED @ if s" cancelled" exit then
   c WARMED? if s" warm" exit then
   l LEDGER-CODE @ {: fault:n :}
   fault E-TIER = if s" tier_unavailable" exit then
   fault 0<> if s" failed" exit then
   s" ok" ;

\ The ms from the send's dispatch to its transfer's end.
: SENT-MS ( ^ledger -- n )
   {: l :}
   l LEDGER-ENDED-NS @ l LEDGER-STARTED-NS @ - TIME:NS-PER-MS / ;

\ The ms from the start of the send's transfer to its reply's first byte,
\ none when no byte came.
: FIRST-BYTE ( ^call -- option<n> )
   RECEIPT RECEIPT-FIRST-BYTE @ {: us:n :}
   us 0= if OPTION:NONE else us US-PER-MS / OPTION:SOME then ;

\ The call's accounting record, the JSON object RECORDER!'s record receives.
\ outcome is OUTCOME$. A send the provider throttled has throttled true; any
\ other has no such member. served_model is the model the reply names and
\ served_at its created_at, in seconds since the epoch, each null when the
\ reply names none. request_bytes is 0 for a send never dispatched. held_ms
\ is the ms the send was held for its window, first_byte_ms FIRST-BYTE, null
\ when none came, and resend the rests its call began before it, 0 for its
\ first send. A WEB-SEARCH! call whose reply held an output has web_searches,
\ the web search calls in it; any other has no such member. started_at is the
\ wall clock's ms since the epoch at the instant duration_ms is timed from.
: CALL-RECORD ( ^call -- )
   {: c :}
   c LEDGER {: l :}
   l SEND-FAULT {: fault:n :}
   c JOURNAL-RECORD-BYTES c RESET-BYTES
   c WRITER c JOURNAL-RECORD-BYTES JSON:OPEN drop
   c WRITER JSON:WRITE-OBJECT-START
   s" kind" c MODEL-CALL:KIND @ MATCH call-kind
      chat OF s" generation" ENDOF
      embed OF s" embedding" ENDOF
      tally OF s" input_tokens" ENDOF
      compaction OF s" compaction" ENDOF
   ;MATCH JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA s" backend" c BACKEND$ JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA s" model" c SENT-MODEL$ JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA s" effort" c MODEL-CALL:KIND @ MATCH call-kind
      chat OF c EFFORT$ STR:LEN 0<> ENDOF
      embed OF false ENDOF
      tally OF c EFFORT$ STR:LEN 0<> ENDOF
      compaction OF false ENDOF
   ;MATCH if
      c EFFORT$ JSON:WRITE-FIELD-S
   else JSON:WRITE-FIELD-NULL then
   JSON:WRITE-COMMA s" service_tier"
   c SERVED-BY SERVED-BY-TIER @ SERVED-FIELD
   JSON:WRITE-COMMA s" requested_tier" c MODEL-CALL:KIND @ MATCH call-kind
      chat OF c TIER$ STR:LEN 0<> ENDOF
      embed OF false ENDOF
      tally OF false ENDOF
      compaction OF c TIER$ STR:LEN 0<> ENDOF
   ;MATCH if
      c TIER$ JSON:WRITE-FIELD-S
   else JSON:WRITE-FIELD-NULL then
   JSON:WRITE-COMMA s" served_model"
   c SERVED-BY SERVED-BY-MODEL @ SERVED-FIELD
   JSON:WRITE-COMMA s" served_at"
   c SERVED-BY SERVED-BY-CREATED @ COUNT-FIELD
   JSON:WRITE-COMMA s" purpose" c LABEL$ JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA s" outcome" c OUTCOME$ JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA s" fault" fault NONZERO COUNT-FIELD
   JSON:WRITE-COMMA s" http_status" c MODEL-CALL:HTTP-STATUS @ NONZERO COUNT-FIELD
   l LEDGER-THROTTLED @ if
      JSON:WRITE-COMMA s" throttled" true JSON:WRITE-FIELD-BOOL
   then
   JSON:WRITE-COMMA s" incomplete_reason" c MODEL-CALL:INCOMPLETE-U @ 0<> if
      c CONTENT-BUF HELD c MODEL-CALL:INCOMPLETE-U @ SPAN:TAKE SPAN:$ JSON:WRITE-FIELD-S
   else JSON:WRITE-FIELD-NULL then
   JSON:WRITE-COMMA s" request_bytes"
   l LEDGER-DISPATCHED @ if c BODY-LEN else 0 then JSON:WRITE-FIELD-INT
   c MODEL-CALL:KIND @ MATCH call-kind
      chat OF
         JSON:WRITE-COMMA s" prefix_bytes"
         c GEN$ STR:LEN c REQUEST REQUEST-SYSTEM SLOT-GIVEN + c FORM$ STR:LEN + JSON:WRITE-FIELD-INT
         JSON:WRITE-COMMA s" prefix_hash" c PREFIX-HASH$ JSON:WRITE-FIELD-S
      ENDOF
      embed OF ENDOF
      tally OF ENDOF
      compaction OF ENDOF
   ;MATCH
   JSON:WRITE-COMMA s" duration_ms" l SENT-MS JSON:WRITE-FIELD-INT
   JSON:WRITE-COMMA s" started_at" l LEDGER-STARTED-AT @ JSON:WRITE-FIELD-INT
   JSON:WRITE-COMMA s" held_ms" l LEDGER-HELD-MS @ JSON:WRITE-FIELD-INT
   JSON:WRITE-COMMA s" first_byte_ms" c FIRST-BYTE COUNT-FIELD
   JSON:WRITE-COMMA s" resend" c RECEIPT RECEIPT-RESENDS @ JSON:WRITE-FIELD-INT
   JSON:WRITE-COMMA s" input_tokens" c TOKENS TOKENS-INPUT @ COUNT-FIELD
   JSON:WRITE-COMMA s" cached_tokens" c TOKENS TOKENS-CACHED @ COUNT-FIELD
   JSON:WRITE-COMMA s" cache_write_tokens" c TOKENS TOKENS-WRITTEN @ COUNT-FIELD
   c LIFETIME-FIELDS
   JSON:WRITE-COMMA s" output_tokens" c TOKENS TOKENS-OUTPUT @ COUNT-FIELD
   JSON:WRITE-COMMA s" reasoning_tokens" c TOKENS TOKENS-REASONING @ COUNT-FIELD
   c TOKENS TOKENS-SEARCHES @ MATCH option
      none OF ENDOF
      some OF {: n:n :}
         JSON:WRITE-COMMA s" web_searches" n JSON:WRITE-FIELD-INT
      ENDOF
   ;MATCH
   JSON:WRITE-OBJECT-END drop
   c WRITER JSON:CLOSE ;

: REJECT-RUN ( ^ledger -- ^ledger )
   {: l :}
   true l LEDGER-JUDGING !
   [: l LEDGER-CONTEXT @ l LEDGER-CALL-ID @ l LEDGER-REJECT @ execute ;]
   [: false l LEDGER-JUDGING ! ;] finally
   l ;

: RECORD-RUN ( ^call -- ^call )
   {: c :}
   c CALL-RECORD
   c LEDGER {: l :}
   l LEDGER-CONTEXT @ c JOURNAL-RECORD$ l LEDGER-RECORD @ execute
   l LEDGER-CALL-ID !
   c ;

\ The entry of the purpose PURPOSE! left pending, plus one; 0 is none.
: PENDING-PURPOSE ( ^call -- n )
   {: c :}
   c PENDING$ c FIND-PURPOSE ;

\ A call starts: its pending purpose becomes its label, required when a
\ recorder is installed, and selects the purpose's entry. A fault before it
\ sends reports no HTTP status, as PARTS-RESET and INPUT-RESET ensure for the
\ builders.
: START-LEDGER ( ^call -- )
   {: c :}
   c REQUIRE-REST
   0 c MODEL-CALL:HTTP-STATUS !
   c LEDGER {: l :}
   l LEDGER-PENDING-U @ {: u:n :}
   u l LEDGER-LABEL-U !
   c PENDING-PURPOSE c PICK-CELL !
   0 l LEDGER-PENDING-U !
   l LEDGER-WARM-PENDING @ l LEDGER-WARM !
   false l LEDGER-WARM-PENDING !
   false l LEDGER-DISPATCHED !
   0 l LEDGER-CALL-ID !
   false l LEDGER-REQUEST-HELD !
   false l LEDGER-JUDGING !
   false l LEDGER-RECORDED !
   0 l LEDGER-FAULT !
   c RECORD-TEXT-BUF BUF:CLEAR
   0 l LEDGER-TRANSPORT !
   false l LEDGER-THROTTLED !
   construct tier-step preferred c RECEIPT RECEIPT-TIER !
   construct resend-step sending c RECEIPT RECEIPT-RESEND !
   construct send-step looking c RECEIPT RECEIPT-SEND !
   0 l LEDGER-HELD-MS !
   0 c RECEIPT RECEIPT-RESENDS !
   0 c RECEIPT RECEIPT-RESTED !
   false c RECEIPT RECEIPT-REFUSED !
   0 c RECEIPT RECEIPT-LOOK-FAULT !
   false c RECEIPT RECEIPT-ALERTED !
   0 c RECEIPT RECEIPT-BEGUN !
   l LEDGER-READY @ u 0= and if E-STATE throw then ;

\ Whether the call's current send is recorded: with a recorder installed, when
\ it was dispatched or the recorder has run for an earlier send of the call,
\ thrown or not.
: RECORDS? ( ^ledger -- bool )
   {: l :}
   l LEDGER-READY @ 0= if false exit then
   l LEDGER-DISPATCHED @ l LEDGER-RECORDED @ or ;

\ Keeps a landed send's fault and cut for its record and its MODEL:LOG line.
: END-LEDGER ( n bool ^call -- )
   {: code:n cancelled:bool c :}
   c LEDGER {: l :}
   code l LEDGER-CODE !
   cancelled l LEDGER-CANCELLED ! ;

\ Whether the provider's reply rejected the request for its size or did not
\ finish: a fault the caller may answer by asking for less.
: REJECTION? ( n -- bool ) dup E-CAPACITY = swap E-INCOMPLETE = or ;

\ Writes in v a rejection's journal record: the call's configuration, the
\ rejection, capacity or incomplete, the provider's reply as received, a reply
\ cut short with the output it streamed or the size rejection's body, and the
\ recorded call id when there is one. A replay reads only the rejection. It is
\ the send's code, read from the ledger, which a cut does not change when it
\ makes the outcome E-CANCELLED.
: REJECTION-RECORD ( n ^VEC:vector<u8> ^call -- )
   {: id:n v:^ c :}
   v c RECORD-OPEN
   JSON:WRITE-COMMA s" rejection"
   c LEDGER LEDGER-CODE @ E-CAPACITY = if s" capacity" else
      s" incomplete" then JSON:WRITE-FIELD-S
   JSON:WRITE-COMMA s" response" c RESPONSE$ JSON:WRITE-FIELD-S
   id CALL-ID-FIELD
   JSON:WRITE-OBJECT-END drop
   c WRITER JSON:CLOSE ;

\ Writes in v the journal record of the send being accounted, id its recorded
\ call id; false for one that leaves none.
: SEND-RECORD ( n ^VEC:vector<u8> ^call -- bool )
   {: id:n v:^ c :}
   c RECEIPT RECEIPT-STEP @ MATCH land-step
      settling OF false ENDOF
      recording OF false ENDOF
      serving OF id v c JOURNAL-RECORD true ENDOF
      rejecting OF id v c REJECTION-RECORD true ENDOF
      putting OF id v c JOURNAL-RECORD true ENDOF
      putting-rejection OF id v c REJECTION-RECORD true ENDOF
      landed OF false ENDOF
   ;MATCH ;

\ Puts the send's record under its journal input; the room a past record took
\ is given back.
: JOURNAL-PUT ( ^call -- )
   {: c :}
   c JOURNAL-RECORD-BYTES c RESET-BYTES
   c LEDGER LEDGER-CALL-ID @ c JOURNAL-RECORD-BYTES c SEND-RECORD drop
   c JOURNAL-HOLD
   c MODEL-CALL:JOURNAL-CONTEXT @ c JOURNAL-INPUT-SPAN$
   c JOURNAL-RECORD$ c MODEL-CALL:JOURNAL-PUT @ execute ;

: PREP-JOURNAL-CHAT ( ^call -- )
   {: c :}
   c REQUIRE-REST
   c CHECK-CHAT
   c FINISH-INPUT
   construct call-kind chat c JOURNAL-GEN-INPUT ;

: PREP-JOURNAL-COUNT ( ^call -- )
   {: c :}
   c REQUIRE-REST
   c CHECK-CHAT
   c FINISH-INPUT
   construct call-kind tally c JOURNAL-GEN-INPUT ;

: PREP-JOURNAL-COMPACT ( ^call -- )
   {: c :}
   c REQUIRE-REST
   c CHECK-INPUT
   c FINISH-INPUT
   construct call-kind compaction c JOURNAL-GEN-INPUT ;

: PREP-JOURNAL-EMBED ( ^call -- )
   {: c :}
   c REQUIRE-REST
   c CHECK-EMBED
   c JOURNAL-EMBED-INPUT ;

\ Whether the call's resend machine is sending: its send is out, or has
\ landed or been held and not yet been sensed.
: SENDING? ( ^call -- bool )
   RECEIPT RECEIPT-RESEND @ MATCH resend-step
      sending OF true ENDOF
      begun OF false ENDOF
      resting OF false ENDOF
      resuming OF false ENDOF
      held OF false ENDOF
      done OF false ENDOF
   ;MATCH ;

\ Whether the send machine left the call's send held for its window.
: HELD-SEND? ( ^call -- bool )
   RECEIPT RECEIPT-SEND @ MATCH send-step
      looking OF false ENDOF
      building OF false ENDOF
      pacing OF false ENDOF
      sending OF false ENDOF
      out OF false ENDOF
      held OF true ENDOF
      ended OF false ENDOF
   ;MATCH ;

public

: INCOMPLETE-REASON$ ( ^call -- str )
   {: c :}
   c CONTENT-BUF HELD c MODEL-CALL:INCOMPLETE-U @ SPAN:TAKE SPAN:$ ;
\ The last call's provider message from its rejected HTTP reply or failed
\ response; empty when none.
: ERROR$ ( ^call -- str ) ERROR-BUF BUFFER$ ;

private

\ Whether fault n's line names the reply's body: always for a reply MODEL
\ could not use (E-RESPONSE, E-REFUSED), else a non-empty body that came with
\ a status and neither an OK status with no provider message nor a provider
\ message that no stream error event carried.
: BODY? ( n ^call -- bool )
   {: code:n c :}
   c MODEL-CALL:HTTP-STATUS @ {: status:n :}
   code E-RESPONSE = code E-REFUSED = or if true exit then
   status 0= if false exit then
   c STREAM STREAM-FAULT @ 0<> {: event:bool :}
   c ERROR$ STR:LEN 0<> {: told:bool :}
   status 200 = told 0= and event 0= and if false exit then
   told event 0= and if false exit then
   c RESPONSE$ STR:LEN 0<> ;

\ Whether the call's fault n is STATUS-FAULT's E-CONFIG: a 404, or a 403 whose
\ body says there is no such model.
: UNKNOWN-MODEL-REPLY? ( n ^call -- bool )
   MODEL-CALL:HTTP-STATUS @ {: code:n status:n :}
   status 404 = status 403 = or code E-CONFIG = and ;

\ The reply's status, the error code and provider message it names, and its
\ body's size when BODY? names it: the body is customer text, written only on
\ BODY-LINE's debug line. For STREAM-CHECK's E-TRANSPORT, the only one with a
\ status, the type of the stream's last event.
: REPLY+ ( n ^call -- )
   {: code:n c :}
   c MODEL-CALL:HTTP-STATUS @ {: status:n :}
   code c UNKNOWN-MODEL-REPLY? if
      s"  status " LOG:TEXT+ status LOG:INT+
      s" : unknown configured model" LOG:TEXT+ exit
   then
   c ERROR-CODE-BYTES VEC:BYTES {: named:str :}
   code E-TRANSPORT = status 200 = and {: early:bool :}
   code E-RESPONSE = code E-REFUSED = or early or {: unusable:bool :}
   c ERROR$ STR:LEN 0<> unusable 0= and {: told:bool :}
   unusable 0= if
      status 0= if exit then
      status 200 = told 0= and c STREAM STREAM-FAULT @ 0= and if exit then
   then
   s"  status " LOG:TEXT+ status LOG:INT+
   named STR:LEN 0<> if s"  code " LOG:TEXT+ named LOG:TEXT+ then
   told if s" : " LOG:TEXT+ c ERROR$ LOG:TEXT+ then
   early if
      s" , last event " LOG:TEXT+ c STREAM STREAM-LAST @ c EVENT-TYPE$ LOG:TEXT+
   then
   code c BODY? 0= if exit then
   s"  body " LOG:TEXT+ c RESPONSE$ STR:LEN LOG:INT+ s"  B" LOG:TEXT+ ;


\ libcurl's CURL_HTTP_VERSION_* as HTTP names it; empty for none.
: VERSION$ ( n -- str )
   {: v:n :}
   v 1 = if s" 1.0" exit then
   v 2 = if s" 1.1" exit then
   v 3 = if s" 2" exit then
   v 30 = if s" 3" exit then
   s" " ;

: VERSION+ ( ^receipt -- )
   RECEIPT-VERSION @ VERSION$ {: v:str :}
   v STR:LEN 0= if exit then
   s" , HTTP/" LOG:TEXT+ v LOG:TEXT+ ;

: FIRST-BYTE+ ( ^receipt -- )
   RECEIPT-FIRST-BYTE @ {: us:n :}
   us 0= if s" , no first byte" LOG:TEXT+ exit then
   s" , first byte after " LOG:TEXT+
   us US-PER-MS / LOG:INT+ s"  ms" LOG:TEXT+ ;

\ The reply's status when one came and REPLY+ names none.
: CONNECTION-STATUS+ ( ^call -- )
   {: c :}
   c RECEIPT RECEIPT-RESPONSE-STATUS @ {: status:n :}
   status 0= c MODEL-CALL:HTTP-STATUS @ 0<> or if exit then
   s" , status " LOG:TEXT+ status LOG:INT+ ;

\ The connection the failed transfer used and whether it opened it, the
\ reply's HTTP version and status, the body bytes received, the errno a socket
\ call of its own set, when one did, and when the first byte came; for a
\ request never sent, only the id and whether it was new.
: CONNECTION+ ( ^call -- )
   {: c :}
   c RECEIPT {: r :}
   r RECEIPT-CONNECTION @ {: id:n :}
   id 0 < if s" ; no connection" LOG:TEXT+ exit then
   s" ; connection " LOG:TEXT+ id LOG:INT+
   r RECEIPT-CONNECTS @ 0<> {: opened:bool :}
   r RECEIPT-SENT-BYTES @ 0= if
      opened if s"  new" LOG:TEXT+ then
      s" , request never sent" LOG:TEXT+ exit
   then
   opened if s"  new" else s"  reused" then LOG:TEXT+
   r VERSION+
   c CONNECTION-STATUS+
   s" , " LOG:TEXT+ r RECEIPT-RECEIVED @ LOG:INT+ s"  B received" LOG:TEXT+
   r RECEIPT-OS-ERRNO @ {: e:n :}
   e 0<> if
      s" , errno " LOG:TEXT+ e LOG:INT+
      s"  (" LOG:TEXT+ e FS:ERRNO$ LOG:TEXT+ s" )" LOG:TEXT+
   then
   r FIRST-BYTE+ ;

\ The text the call's outcome n was thrown with, when n is its outcome and
\ the throw stated one, as USAGE-CHECK's E-RESPONSE does.
: STATED+ ( n ^call -- )
   {: code:n c :}
   c RECEIPT RECEIPT-OUTCOME @ code <> if exit then
   c OUTCOME-TEXT-BUF BUFFER$ {: t:str :}
   t STR:LEN 0= if exit then
   s"  " LOG:TEXT+ t LOG:TEXT+ ;

: CAUSE+ ( n ^call -- )
   {: code:n c :}
   code E-INCOMPLETE = c INCOMPLETE-REASON$ STR:LEN 0<> and if
      s"  incomplete " LOG:TEXT+ c INCOMPLETE-REASON$ LOG:TEXT+
   then
   code E-RESPONSE = if code c STATED+ then
   c LEDGER LEDGER-TRANSPORT @ {: rc:n :}
   rc 0<> if rc c RECEIPT CURL+ then
   code E-TRANSPORT = code E-TIMEOUT = or if c CONNECTION+ then ;

\ The ms after dispatch the call's stream carried its first output event
\ (response.output_*); none when it carried none.
: FIRST-OUTPUT ( ^call -- option<n> )
   {: c :}
   c STREAM STREAM-OUTPUT-NS @ {: at:n :}
   at 0= if OPTION:NONE exit then
   at c LEDGER LEDGER-STARTED-NS @ - TIME:NS-PER-MS / OPTION:SOME ;

\ The count of each event type the stream carried, its added output items by
\ type and a message's by phase, and how long after dispatch its first output
\ event came; nothing when it carried none.
: EVENTS+ ( ^call -- )
   {: c :}
   c EVENT-TYPE-COUNT {: seen:n :}
   seen 0= if exit then
   s" ; events" LOG:TEXT+
   seen 0 ?do
      s"  " LOG:TEXT+ i c EVENT-TYPE$ LOG:TEXT+
      s" =" LOG:TEXT+ i 2 c EVENT-CELL @ LOG:INT+
   loop
   c FIRST-OUTPUT MATCH option
      none OF s" ; no output" LOG:TEXT+ ENDOF
      some OF
         s" ; first output after " LOG:TEXT+ LOG:INT+ s"  ms" LOG:TEXT+
      ENDOF
   ;MATCH ;


\ The call's kind and model.
: KIND+ ( ^call -- )
   {: c :}
   c MODEL-CALL:KIND @ MATCH call-kind
      chat OF s" chat " ENDOF
      embed OF s" embed " ENDOF
      tally OF s" count " ENDOF
      compaction OF s" compact " ENDOF
   ;MATCH LOG:TEXT+
   c SENT-MODEL$ LOG:TEXT+ ;

\ Where a failed send went, after its numbers: the text LOG-NOTE! set and a
\ colon, when one is set, the request's URL and the response id once known.
: PLACE+ ( ^call -- )
   {: c :}
   s" , " LOG:TEXT+
   c NOTE$ {: note:str :}
   note STR:LEN 0<> if note LOG:TEXT+ s" : " LOG:TEXT+ then
   c REQUEST-URL$ LOG:TEXT+
   c RESPONSE-ID$ STR:LEN 0<> if s"  " LOG:TEXT+ c RESPONSE-ID$ LOG:TEXT+ then ;

\ The debug line of the reply's body a failed send's line names by size only.
: BODY-LINE ( n ^call -- )
   {: code:n c :}
   code c UNKNOWN-MODEL-REPLY? code c BODY? 0= or if exit then
   LOG:DEBUG s" model" LOG:LINE
   c KIND+ c PLACE+ s"  body: " LOG:TEXT+ c RESPONSE$ LOG:TEXT+
   LOG:;LINE ;


: KEY-REASON$ ( key-fault -- str )
   MATCH key-fault
      none OF s" " ENDOF
      missing OF s" not found" ENDOF
      empty OF s" empty" ENDOF
      unprintable OF s" not printable" ENDOF
      denied OF s" access denied" ENDOF
      unavailable OF s" store unavailable" ENDOF
      config OF s" store not set up, or service or account invalid" ENDOF
      rejected OF s" rejected by the provider" ENDOF
      wrong OF s" rejected by the provider" ENDOF
   ;MATCH ;

: KEY-FAILED? ( ^call -- bool )
   RECEIPT RECEIPT-KEY-READ @ KEY-REASON$ STR:LEN 0<> ;


\ The key's service and account and why it failed, in its read or at the
\ provider; nothing when it did not.
: KEY+ ( ^call -- )
   {: c :}
   c KEY-FAILED? 0= if exit then
   c KEY-SPEC$ {: spec:str :}
   c MODEL-CALL:KEY-SPLIT @ {: su:n :}
   s"  key service " LOG:TEXT+ spec STR:DATA su >str LOG:TEXT+
   s" , account " LOG:TEXT+ spec STR:DATA su + spec STR:LEN su - >str LOG:TEXT+
   s" : " LOG:TEXT+ c RECEIPT RECEIPT-KEY-READ @ KEY-REASON$ LOG:TEXT+ ;


\ The numbers of a failed chat, embed, count or compaction send's line: its
\ kind and model, the code's name, a failed key's service, account and reason,
\ the reply's status, the ms from dispatch to the transfer's end for a send
\ that went out, the code's cause, a failed transfer's connection, and a chat
\ stream's events, its added output items counted by type and a message's by
\ phase.
: FAILURE+ ( n ^call -- )
   {: code:n c :}
   c KIND+
   s"  " LOG:TEXT+ code ERROR:NAME$ dup STR:LEN 0= if drop code FMT:INT$ then
   LOG:TEXT+
   c KEY+
   code c REPLY+
   c LEDGER {: l :}
   l LEDGER-DISPATCHED @ if
      s"  in " LOG:TEXT+ l SENT-MS LOG:INT+ s"  ms" LOG:TEXT+
   then
   code c CAUSE+
   c EVENTS+ ;

: REPORT+ ( n ^call -- )
   {: code:n c :}
   code c FAILURE+
   c PLACE+ ;

\ Whether the call's fault n clears without a person: the provider away (a
\ spent quota is E-QUOTA and ends the call), a cut stream or lost transfer, a key store that did
\ not answer. RESEND-WAIT! rests such a fault, and one PERSON-CLEARS?.
: CLEARS? ( n ^call -- bool )
   {: code:n c :}
   code SECRET:E-UNAVAILABLE = if true exit then
   code E-UNAVAILABLE = if true exit then
   code E-TRANSPORT <> if false exit then
   c LEDGER LEDGER-TRANSPORT @ {: rc:n :}
   rc 0= rc CURL:>CODE CURL:LOST? or ;

: PROVIDER-REJECTED? ( key-fault -- bool )
   MATCH key-fault
      none OF false ENDOF
      missing OF false ENDOF
      empty OF false ENDOF
      unprintable OF false ENDOF
      denied OF false ENDOF
      unavailable OF false ENDOF
      config OF false ENDOF
      rejected OF true ENDOF
      wrong OF true ENDOF
   ;MATCH ;

\ Whether the call's fault n is a refusal of its account or key, which a
\ person clears: a spent quota, a key the
\ provider rejected, waited out until the store holds another when it does not
\ know the key, a key store that refused the read.
: PERSON-CLEARS? ( n ^call -- bool )
   {: code:n c :}
   code E-QUOTA = code SECRET:E-ACCESS = or if true exit then
   code E-KEY <> if false exit then
   c RECEIPT RECEIPT-KEY-READ @ PROVIDER-REJECTED? ;

\ One line for a failed call: a warning for a rejection or a fault that clears
\ without a person, else an error.
: REPORT ( n ^call -- )
   {: code:n c :}
   code REJECTION? code c CLEARS? or
   code E-QUOTA = c RECEIPT RECEIPT-QUOTA-FIRST @ 0= and or if LOG:WARN else LOG:ERROR then
   s" model" LOG:LINE
   code c REPORT+
   LOG:;LINE
   code c BODY-LINE ;

\ Writes a throttled WINDOWED? call's window: its tokens and requests meters
\ that were reported and the tokens out; nothing when neither was.
: THROTTLE+ ( ^call -- )
   {: c :}
   c LEDGER LEDGER-THROTTLED @ c WINDOWED? and 0= if exit then
   c WINDOW-SHOWN {: tk-left:n tk-limit:n rq-left:n rq-limit:n out:n :}
   tk-limit 0< rq-limit 0< and if exit then
   s" , window " tk-left tk-limit rq-left rq-limit METERS+
   s" , " LOG:TEXT+ out LOG:INT+ s"  tokens out" LOG:TEXT+ ;

\ The class of a fault RESENDS? rests: key for a key the provider or
\ its store refused, throttled, unavailable, transport, or secret for a key
\ store that did not answer.
: REST-CLASS$ ( n ^call -- str )
   {: code:n c :}
   code E-KEY = code SECRET:E-ACCESS = or if s" key" exit then
   c LEDGER LEDGER-THROTTLED @ if s" throttled" exit then
   code E-UNAVAILABLE = if s" unavailable" exit then
   code E-TRANSPORT = if s" transport" exit then
   s" secret" ;

\ Whether the call's fault n is its first since START that PERSON-CLEARS?, and
\ keeps that it had one.
: ALERTS? ( n ^call -- bool )
   {: code:n c :}
   code c PERSON-CLEARS? 0= if false exit then
   c RECEIPT RECEIPT-ALERTED @ if false exit then
   true c RECEIPT RECEIPT-ALERTED !
   true ;

\ Whether the call's last send failed for a key the provider does not know.
: KEY-WRONG? ( ^call -- bool )
   RECEIPT RECEIPT-KEY-READ @ construct key-fault wrong KEY-FAULT-EQ ;

\ Writes what a call that rests ms waits for: another key, or the ms and which
\ resend follows them, 1 the first.
: WAITS+ ( n ^call -- )
   {: ms:n c :}
   c KEY-WRONG? if s" , waits for another key" LOG:TEXT+ exit then
   s" , rests " LOG:TEXT+ ms LOG:INT+ s"  ms before resend " LOG:TEXT+
   c RECEIPT RECEIPT-RESENDS @ LOG:INT+ ;

\ The line of a send that rests ms: its class and, when it PERSON-CLEARS?,
\ that a person must act, what it waits for (WAITS+), the ms of the call's
\ rests so far, this one included, and a throttled WINDOWED? call's window,
\ joined by commas. A warning, but an error at the call's first rest a person
\ must end, so an alert on errors comes once a call.
: REST-REPORT ( n n ^call -- )
   {: ms:n code:n c :}
   code c ALERTS? if LOG:ERROR else LOG:WARN then s" model" LOG:LINE
   code c FAILURE+
   s" , " LOG:TEXT+ code c REST-CLASS$ LOG:TEXT+
   code c PERSON-CLEARS? if
      s" , a person must act, then the call goes on by itself" LOG:TEXT+
   then
   ms c WAITS+
   s" , " LOG:TEXT+ c RECEIPT RECEIPT-RESTED @ LOG:INT+ s"  ms in rests" LOG:TEXT+
   c THROTTLE+
   c PLACE+
   LOG:;LINE
   code c BODY-LINE ;

\ How a send's recorder ended: kept, returned or not to run; saved, returned
\ having taken the send's journal record; faulted, thrown.
ENUM record-event kept saved faulted ;ENUM
ENUM put-event put ;ENUM

\ Keeps n as the call's outcome unless one is kept.
: KEEP-FAULT ( n ^call -- )
   {: fault:n c :}
   c RECEIPT RECEIPT-OUTCOME @ 0= if fault c OUTCOME! then ;

: RUN-STEP ( ^call [ ^call -- ^call ] -- ^call [ ^call -- ^call ] )
   {: c step :}
   c step execute drop
   c step ;

\ Runs the step on the call while it keeps no outcome, keeping the step's fault.
: CHECK-STEP ( ^call [ ^call -- ^call ] -- )
   {: c step :}
   c RECEIPT RECEIPT-OUTCOME @ 0<> if exit then
   c step [: RUN-STEP ;] catch {: code:n :} 2drop
   code c KEEP-FAULT ;


\ Whether the send's request left: dispatched, or its transfer failed.
: LEFT? ( ^call -- bool )
   LEDGER {: l :}
   l LEDGER-DISPATCHED @ l LEDGER-TRANSPORT @ 0<> or ;

\ How a run that kept fault n, 0 for none, ended with no CANCEL.
: RUN-ENDING ( n bool ^call -- ending )
   {: fault:n replayed:bool c :}
   replayed if
      fault 0= if construct ending replayed exit then
      construct ending replay-failed exit
   then
   fault 0= if construct ending served exit then
   c LEFT? 0= if construct ending unsent exit then
   fault REJECTION? if construct ending rejected exit then
   construct ending failed ;

\ The ending of a run a CANCEL ended before it landed: after a failure its
\ send met first, whose line it keeps, or alone. A send whose transfer the
\ CANCEL cut met none (E-CANCELLED).
: CUT-ENDING ( n bool ^call -- ending )
   {: fault:n replayed:bool c :}
   fault 0= fault E-CANCELLED = or replayed or if
      construct ending cut exit
   then
   c LEFT? 0= if construct ending cut-unsent exit then
   construct ending cut-failed ;

\ The ending of a run that kept fault n, cut when cancelled, kept in the
\ receipt for REST-OUT? and TIER-OUT?.
: KEPT-ENDING ( n bool bool ^call -- ending )
   {: fault:n replayed:bool cancelled:bool c :}
   cancelled if fault replayed c CUT-ENDING
   else fault replayed c RUN-ENDING then
   dup OPTION:SOME c RECEIPT RECEIPT-ENDING ! ;

\ Lands the run and stores its ending in one gate hold; answers whether the
\ call is marked cancelled, a stop before its request left marking it here.
: END-RUN ( n bool ^call -- bool ending )
   {: fault:n replayed:bool c :}
   c MODEL-CALL:GATE @ TASK:WAIT-SEM
   [: c MODEL-CALL:STOPPED @ c LEFT? 0= and if
         true c MODEL-CALL:CANCELLED !
      then
      construct call-state landed c MODEL-CALL:STATE !
      c MODEL-CALL:CANCELLED @ dup  fault replayed rot c KEPT-ENDING ;]
   [: c MODEL-CALL:GATE @ TASK:SIGNAL-SEM ;] finally ;

\ Ends the call's transfer, charge, decoder and handle, narrows its chunk, wipes
\ its header, parses its reply, keeps the first fault, lands it, answers its end.
: SETTLE-SENSE ( ^call -- ending )
   {: c :}
   c RECEIPT {: r :}
   r RECEIPT-REPLAYED @ {: replayed:bool :}
   c END-TRANSFER
   c UNCHARGE
   replayed 0= if c [: RECEIPT-CHECK ;] CHECK-STEP then
   c STREAM STREAM-DECODER @ MATCH option
      none OF ENDOF
      some OF {: d:SSE:decoder :}
         [: d SSE:CLOSE ;] catch {: closed:n :}
         closed c KEEP-FAULT
      ENDOF
   ;MATCH
   OPTION:NONE c STREAM STREAM-DECODER !
   replayed 0= if
      c MODEL-CALL:KIND @ MATCH call-kind
         chat OF c [: STREAM-CHECK ;] CHECK-STEP ENDOF
         embed OF ENDOF
         tally OF ENDOF
         compaction OF ENDOF
      ;MATCH
   then
   c MODEL-CALL:HANDLE @ MATCH option
      none OF ENDOF
      some OF {: h:CURL:handle :}
         \ The transfer writes the chunk until its handle is cleaned up.
         [: h CURL:CLEANUP  c NARROW-CHUNK ;] catch {: freed:n :}
         freed c KEEP-FAULT
      ENDOF
   ;MATCH
   OPTION:NONE c MODEL-CALL:HANDLE !
   replayed 0= if
      c HEADER-WIPE
      c MODEL-CALL:KIND @ MATCH call-kind
         chat OF c [: CHAT-PARSE ;] CHECK-STEP ENDOF
         embed OF c [: EMBED-PARSE ;] CHECK-STEP ENDOF
         tally OF c [: COUNT-PARSE ;] CHECK-STEP ENDOF
         compaction OF c [: COMPACT-PARSE ;] CHECK-STEP ENDOF
      ;MATCH
   then
   r RECEIPT-OUTCOME @ {: fault:n :}
   replayed 0= if fault E-QUOTA = c LEFT? 0= and 0= if fault c QUOTA-RESULT then
      r RECEIPT-QUOTA-CLEARED @ if
         LOG:INFO s" model" LOG:LINE s" account quota restored" LOG:TEXT+
         c PLACE+ LOG:;LINE then then
   fault replayed c END-RUN {: cancelled:bool e :}
   fault cancelled c END-LEDGER
   e ;

: LAND-CUT ( ^call -- ) E-CANCELLED swap OUTCOME! ;


\ Records the send when RECORDS? says so, keeping the recorder's fault; the
\ recorder has run for the call once it returns or throws.
: RECORDED ( ^call -- record-event )
   {: c :}
   c LEDGER {: l :}
   l RECORDS? 0= if
      construct record-event kept exit
   then
   false l LEDGER-TAKEN !
   c [: RECORD-RUN ;] catch {: rc:n :} drop
   true l LEDGER-RECORDED !
   rc l LEDGER-FAULT !
   rc c RECORD-TEXT-BUF CAUGHT-TEXT!
   rc 0<> if construct record-event faulted exit then
   l LEDGER-TAKEN @ if construct record-event saved exit then
   construct record-event kept ;

\ Set by MODEL:LOG: each landed send that went out writes SENT-LOG's line.
variable LOGGING

\ A usage count of the reply and what it counts, when the reply gave it.
: USAGE-COUNT+ ( option<n> str -- )
   swap MATCH option
      none OF drop ENDOF
      some OF s" , " LOG:TEXT+ LOG:INT+ LOG:TEXT+ ENDOF
   ;MATCH ;

\ A streamed send's first output: the ms after dispatch its first output
\ event came, or no output, as a send turned away for its tier has; nothing
\ for a send that does not stream (an embedding, count or compaction).
: FIRST-OUTPUT+ ( ^call -- )
   {: c :}
   c MODEL-CALL:KIND @ MATCH call-kind
      chat OF ENDOF
      embed OF exit ENDOF
      tally OF exit ENDOF
      compaction OF exit ENDOF
   ;MATCH
   c FIRST-OUTPUT MATCH option
      none OF s" , no output" LOG:TEXT+ ENDOF
      some OF s" , first output " LOG:TEXT+ LOG:INT+ s"  ms" LOG:TEXT+ ENDOF
   ;MATCH ;

\ After MODEL:LOG, the info line of a landed send that went out.
: SENT-LOG ( ^call -- )
   {: c :}
   LOGGING @ 0= if exit then
   c LEDGER {: l :}
   l LEDGER-DISPATCHED @ 0= if exit then
   LOG:INFO s" model" LOG:LINE
   c NOTE$ {: note:str :}
   note STR:LEN 0<> if note LOG:TEXT+ s" : " LOG:TEXT+ then
   c LABEL$ {: purpose:str :}
   purpose STR:LEN 0<> if purpose LOG:TEXT+ s"  " LOG:TEXT+ then
   c SENT-MODEL$ LOG:TEXT+ s"  tier " LOG:TEXT+
   c SERVED-BY SERVED-BY-TIER @ VEC:BYTES {: tier:str :}
   tier STR:LEN 0<> if tier else s" none" then LOG:TEXT+
   s"  " LOG:TEXT+ c OUTCOME$ LOG:TEXT+
   s"  in " LOG:TEXT+ l SENT-MS LOG:INT+
   s"  ms, held " LOG:TEXT+ l LEDGER-HELD-MS @ LOG:INT+ s"  ms" LOG:TEXT+
   c FIRST-BYTE MATCH option
      none OF s" , no first byte" LOG:TEXT+ ENDOF
      some OF s" , first byte " LOG:TEXT+ LOG:INT+ s"  ms" LOG:TEXT+ ENDOF
   ;MATCH
   c FIRST-OUTPUT+
   s" , " LOG:TEXT+ c BODY-LEN LOG:INT+ s"  B sent" LOG:TEXT+
   c TOKENS {: t :}
   t TOKENS-SEEN @ if
      t TOKENS-INPUT @ s"  input tokens" USAGE-COUNT+
      t TOKENS-CACHED @ s"  cached tokens" USAGE-COUNT+
      t TOKENS-OUTPUT @ s"  output tokens" USAGE-COUNT+
      t TOKENS-REASONING @ s"  reasoning tokens" USAGE-COUNT+
   then
   s" , resend " LOG:TEXT+ c RECEIPT RECEIPT-RESENDS @ LOG:INT+
   LOG:;LINE ;

: RECORD-SENSE ( ^call -- record-event )
   {: c :}
   c RECORDED
   c SENT-LOG ;

\ Journals a served reply, or a live rejection, so that a replay meets it at
\ the same step and asks for less with no request. A put fault replaces the
\ outcome.
: PUT-SENSE ( ^call -- put-event )
   {: c :}
   c MODEL-CALL:JOURNAL-READY @ if
      c [: dup JOURNAL-PUT ;] catch {: put:n :} drop
      put 0<> if put c OUTCOME! then
   then
   construct put-event put ;

\ A served call whose recorder failed keeps the recorder's fault and its text
\ as its outcome, unless a halt's cut left it E-CANCELLED; the put step that
\ follows journals it as served.
: LAND-UNRECORDED ( ^call -- )
   {: c :}
   c RECEIPT RECEIPT-OUTCOME @ 0<> if exit then
   c LEDGER LEDGER-FAULT @ c RECEIPT RECEIPT-OUTCOME !
   c RECORD-TEXT-BUF BUF:SPAN$ c OUTCOME-TEXT-BUF BUF:REPLACE ;

\ A rejection's failure line; a WARMED? send, which ended as meant, writes none.
: REPORT-OUTCOME ( ^call -- )
   {: c :}
   c WARMED? if exit then
   c RECEIPT RECEIPT-OUTCOME @ c REPORT ;

\ A failed send's line waits for the resend machine, which knows whether the
\ send rests.
: KEEP-REPORT ( ^call -- )
   RECEIPT dup RECEIPT-OUTCOME @ swap RECEIPT-REPORT ! ;

\ Of the faults before a request leaves, only a failed key read was caused
\ outside the program, by the store or the item it holds: its line waits for
\ the resend machine, as a failed send's does.
: KEEP-UNSENT ( ^call -- )
   dup KEY-FAILED? if KEEP-REPORT exit then
   drop ;

\ A send that failed before a CANCEL ended it keeps its failure's line, as it
\ would with no CANCEL, then lands cut.
: CUT-UNSENT ( ^call -- ) dup KEEP-UNSENT LAND-CUT ;
: CUT-FAILED ( ^call -- ) dup KEEP-REPORT LAND-CUT ;

\ The code of the line a failed send keeps, 0 for none, which it then no
\ longer keeps.
: TAKE-REPORT ( ^call -- n )
   RECEIPT {: r :}
   r RECEIPT-REPORT @
   0 r RECEIPT-REPORT ! ;

\ Writes the line a failed send keeps, if any, once.
: REPORT-SENT ( ^call -- )
   {: c :}
   c TAKE-REPORT {: code:n :}
   code 0= if exit then
   code c REPORT ;

\ REPORT-SENT for a send that ended E-TIER at the tier it named and goes again
\ naming none: a warning, since the resend recovers with no person.
: TIER-REPORT ( ^call -- )
   {: c :}
   c TAKE-REPORT {: code:n :}
   code 0= if exit then
   LOG:WARN s" model" LOG:LINE
   code c REPORT+
   s" ; sent again with no tier" LOG:TEXT+
   LOG:;LINE
   code c BODY-LINE ;

\ Lands a call once its run ends: what each ending reports, records, saves and
\ leaves as the outcome. Settling runs in SETTLE, the rest in ACCOUNT. The
\ recorder and the put are steps of their own, so a halt that cuts the put
\ leaves only the put owed. A recorder that took the journal record saved it
\ with what it booked, so no put follows; recording leaves no record to take.
FSM:DEFINE LAND-MACHINE ( ^call ) land-step ending
   IN settling  SETTLE-SENSE
      cut            LAND-CUT        >recording
      cut-unsent     CUT-UNSENT      >recording
      cut-failed     CUT-FAILED      >recording
      replayed       -               >landed
      replay-failed  -               >landed
      served         -               >serving
      unsent         KEEP-UNSENT     >recording
      rejected        REPORT-OUTCOME  >rejecting
      failed         KEEP-REPORT     >recording
   IN recording  RECORD-SENSE ( record-event )
      kept     -  >landed
      saved    -  >landed
      faulted  -  >landed
   IN serving  RECORD-SENSE ( record-event )
      kept     -                >putting
      saved    -                >landed
      faulted  LAND-UNRECORDED  >putting
   IN rejecting  RECORD-SENSE ( record-event )
      kept     -  >putting-rejection
      saved    -  >landed
      faulted  -  >putting-rejection
   IN putting  PUT-SENSE ( put-event )
      put  -  >landed
   IN putting-rejection  PUT-SENSE ( put-event )
      put  -  >landed
   FINAL landed  -
;DEFINE


ENUM lookup-event missed replayed faulted ;ENUM
ENUM build-event built faulted ;ENUM
ENUM pace-event clear short ;ENUM
ENUM dispatch-event armed faulted ;ENUM

\ Restores the journal record in JOURNAL-RECORD-BYTES as the call's reply.
: RESTORE ( ^call -- )
   {: c :}
   true c RECEIPT RECEIPT-REPLAYED !
   c [: dup JOURNAL-RESTORE ;] catch {: code:n :} drop
   code JSON:INPUT-FAULT? if E-RESPONSE else code then c KEEP-FAULT ;

: LOOK-UP ( ^call -- lookup-event )
   {: c :}
   c MODEL-CALL:JOURNAL-READY @ if
      [: c JOURNAL-HOLD c JOURNAL-GET? ;] catch {: hit code:n :}
      code 0<> if
         code c KEEP-FAULT
         c ENDED-NOW
         construct lookup-event faulted exit
      then
      hit if c RESTORE construct lookup-event replayed exit then
   then
   c REQUEST JOURNAL-DROP
   construct lookup-event missed ;

: SEND-MS ( -- ms ) SEND-SECONDS 1000 * >MS ;
: CONNECT-MS ( -- ms ) CONNECT-SECONDS 1000 * >MS ;

: SEND-BOUND ( CURL:handle ^call -- CURL:status )
   {: h:CURL:handle c :}
   h SEND-MS CURL:TIMEOUT! c CHECK-STATUS
   h CONNECT-MS CURL:CONNECT-TIMEOUT! ;

: BOUND ( CURL:handle ^call -- CURL:status )
   {: h:CURL:handle c :}
   c MODEL-CALL:KIND @ MATCH call-kind
      embed OF h c MODEL-CALL:DEADLINE @ >MS CURL:TIMEOUT! ENDOF
      chat OF h c SEND-BOUND ENDOF
      tally OF h c SEND-BOUND ENDOF
      compaction OF h c SEND-BOUND ENDOF
   ;MATCH ;

: WRITE-BODY ( ^call -- ^call )
   {: c :}
   c MODEL-CALL:KIND @ MATCH call-kind
      chat OF c CHAT-BODY ENDOF
      embed OF c EMBED-BODY ENDOF
      tally OF c COUNT-BODY ENDOF
      compaction OF c COMPACT-BODY ENDOF
   ;MATCH
   c ;

\ Builds the send's request body, which pacing measures and POST sends.
: BUILD ( ^call -- build-event )
   {: c :}
   c [: WRITE-BODY ;] catch {: code:n :} drop
   code 0= if construct build-event built exit then
   code c KEEP-FAULT
   c ENDED-NOW
   construct build-event faulted ;

: PACED? ( ^call -- bool )
   {: c :}
   c MODEL-CALL:PACE @ c WINDOWED? and ;

\ Whether the send has room in its window, its charge taken once OWNER-END is
\ registered outside WINDOW-LOCK; else its due goes out under the call's gate.
: ROOM-TAKEN? ( ^call -- bool )
   {: c :}
   TASK:SELF-N 0<> if ['] OWNER-END TASK:SELF TASK:AT-EXIT then
   c WINDOW-DUE {: due:n :}
   due 0= if true exit then
   c MODEL-CALL:GATE @ TASK:WAIT-SEM
   [: due c RECEIPT RECEIPT-DUE ! ;]
   [: c MODEL-CALL:GATE @ TASK:SIGNAL-SEM ;] finally
   false ;

: PACE-SENSE ( ^call -- pace-event )
   {: c :}
   c PACED? 0= if construct pace-event clear exit then
   c ROOM-TAKEN? if construct pace-event clear exit then
   construct pace-event short ;

: HOLD ( ^call -- ) TIME:MONO-NS swap RECEIPT RECEIPT-HELD ! ;

\ The ms a held send has been held since HOLD.
: HOLD-MS ( ^call -- n )
   RECEIPT RECEIPT-HELD @ TIME:MONO-NS swap - TIME:NS-PER-MS / ;

\ Sends the built request on a fresh handle the land machine cleans up; the
\ key is read once and wiped once libcurl copies it.
: POST ( ^call -- ^call )
   {: c :}
   0 c MODEL-CALL:RESPONSE-U !
   0 c MODEL-CALL:HTTP-STATUS !
   c OPEN-HANDLE OPTION:SOME c MODEL-CALL:HANDLE !
   c CALL-HANDLE {: h:CURL:handle :}
   h c SET-HEADERS
   TASK:SELF-N 0<> if ['] OWNER-END TASK:SELF TASK:AT-EXIT then
   c QUOTA-KEY$ drop
   true c QUOTA-DUE 0<> if E-QUOTA throw then
   h c BOUND c CHECK-STATUS
   c REQUEST-URL$ c AS-POST
   c MODEL-CALL:KIND @ MATCH call-kind
      chat OF
         c STREAM STREAM-SSE SSE:OPEN OPTION:SOME c STREAM STREAM-DECODER !
      ENDOF
      embed OF ENDOF
      tally OF ENDOF
      compaction OF ENDOF
   ;MATCH
   c START-TRANSFER
   c ARM
   c ;

: DISPATCH ( ^call -- dispatch-event )
   {: c :}
   c [: POST ;] catch {: code:n :} drop
   code 0= if construct dispatch-event armed exit then
   code c KEEP-FAULT
   c ENDED-NOW
   construct dispatch-event faulted ;

\ The call whose recorder or journal put this task runs (ACCOUNT), for the
\ cleanup a halt's unwind runs, which takes nothing.
TASK:+USER LANDING n
CAST: CALL>N ( ^call -- n )
CAST: N>CALL ( n -- ^call )

: STEP! ( land-step ^call -- ) RECEIPT RECEIPT-STEP ! ;

\ A fault the machine throws becomes the outcome, and the call ends landed.
: LAND-THREW ( n ^call -- )
   {: rc:n c :}
   rc c OUTCOME!
   construct land-step landed c STEP! ;

: SETTLE-RUN ( ^call -- ^call )
   {: c :}
   c construct land-step settling LAND-MACHINE-STEP drop
   c STEP!
   c ;

: SETTLE-CAUGHT ( ^call -- )
   {: c :}
   c [: SETTLE-RUN ;] catch {: rc:n :} drop
   rc 0= if exit then
   rc c [: LAND-THREW ;] [: c PROBE-DROP c END-CALL ;] finally ;

\ Lands a call once its run ends, keeping the next step for ACCOUNT. It runs
\ deferred: a halt while it runs leaves the call landed.
: SETTLE ( ^call -- )
   TASK:DEFER-ENTER
   [: SETTLE-CAUGHT ;] [: TASK:DEFER-LEAVE ;] finally ;

\ Whether the call's recorder or journal put is still to run.
: ACCOUNTING? ( land-step -- bool )
   MATCH land-step
      settling OF false ENDOF
      recording OF true ENDOF
      serving OF true ENDOF
      rejecting OF true ENDOF
      putting OF true ENDOF
      putting-rejection OF true ENDOF
      landed OF false ENDOF
   ;MATCH ;

: ACCOUNT-RUN ( ^call -- ^call )
   {: c :}
   c RECEIPT {: r :}
   begin
      c r RECEIPT-STEP @ LAND-MACHINE-STEP
      swap r RECEIPT-STEP !
   until
   c ;

: ACCOUNT-CAUGHT ( ^call -- )
   {: c :}
   c [: ACCOUNT-RUN ;] catch {: rc:n :} drop
   rc 0= if exit then
   rc c LAND-THREW ;

\ Restores the landing this task held before; a halt's unwind out of the
\ recorder or put leaves the call cut, its step kept for ACCOUNT-OWED.
: LANDING-END ( -- )
   LANDING @ N>CALL {: c :}
   c RECEIPT {: r :}
   r RECEIPT-OUTER @ LANDING !
   r RECEIPT-STEP @ ACCOUNTING? 0= if exit then
   c REPORT-SENT
   c LAND-CUT ;

\ Runs a settled call's recorder and journal put after SETTLE's deferred
\ section: a halt served while they wait leaves the call landed E-CANCELLED,
\ owing the one it cut.
: ACCOUNT ( ^call -- )
   {: c :}
   c RECEIPT {: r :}
   r RECEIPT-STEP @ ACCOUNTING? 0= if exit then
   LANDING @ r RECEIPT-OUTER !
   c CALL>N LANDING !
   c [: ACCOUNT-CAUGHT ;] [: LANDING-END ;] finally ;

\ Whether the step runs the recorder.
: RECORDER-STEP? ( land-step -- bool )
   MATCH land-step
      settling OF false ENDOF
      recording OF true ENDOF
      serving OF true ENDOF
      rejecting OF true ENDOF
      putting OF false ENDOF
      putting-rejection OF false ENDOF
      landed OF false ENDOF
   ;MATCH ;

\ The fault an owed run left on the call, E-CANCELLED before it: the fault
\ of a put, or one the run threw, that replaced the outcome, else that of
\ the recorder when it ran again, else 0.
: OWED-FAULT ( bool ^call -- n )
   {: rerun:bool c :}
   c RECEIPT RECEIPT-OUTCOME @ {: code:n :}
   code E-CANCELLED <> if code exit then
   rerun 0= if 0 exit then
   c LEDGER LEDGER-FAULT @ ;

\ Runs the recorder or journal put a halt cut, deferred, on the calling task,
\ so it ends before the call goes idle or is freed. Only a landed call owes it.
\ Answers the fault the run left, 0 when the call owed nothing or the run
\ succeeded.
: ACCOUNT-OWED ( ^call -- n )
   {: c :}
   c RECEIPT RECEIPT-STEP @ {: step:land-step :}
   step ACCOUNTING? 0= if 0 exit then
   TASK:DEFER-ENTER
   c [: ACCOUNT ;] [: TASK:DEFER-LEAVE ;] finally
   step RECORDER-STEP? c OWED-FAULT ;

\ Settles the call, then runs its recorder and journal put.
: LAND ( ^call -- )
   dup SETTLE ACCOUNT ;

\ Receives the reply, a WINDOWED? call's head first, draining a transfer it
\ ends early; heading, reading and dropping park, not wait.
FSM:DEFINE RECEIVE-MACHINE ( ^call ) receive-step answer
   IN heading       TAKE-HEAD ( head-poll )
      none      -            >parked-heading
      fed       HEAD-REARM   >reading
      spoiled   HEAD-DROP    >dropping
      finished  HEAD-DROP    >dropping
      answered  READ-HEAD    >ended
      failed    -            >ended
   IN head-waiting  TAKE-HEAD-WAIT ( head-poll )
      none      -            >lost
      fed       HEAD-REARM   >waiting
      spoiled   HEAD-DROP    >drop-waiting
      finished  HEAD-DROP    >drop-waiting
      answered  READ-HEAD    >ended
      failed    -            >ended
   IN reading       TAKE ( poll )
      none      -           >parked
      fed       REARM       >reading
      spoiled   DROP-REPLY  >dropping
      finished  DROP-REPLY  >dropping
      done      -           >ended
   IN waiting       TAKE-WAIT
      fed       REARM       >waiting
      spoiled   DROP-REPLY  >drop-waiting
      finished  DROP-REPLY  >drop-waiting
      done      -           >ended
   IN dropping      DISCARD ( poll )
      none      -           >parked-dropping
      fed       REARM-DROP  >dropping
      spoiled   -           >lost
      finished  -           >lost
      done      -           >ended
   IN drop-waiting  DISCARD-WAIT
      fed       REARM-DROP  >drop-waiting
      spoiled   -           >lost
      finished  -           >lost
      done      -           >ended
   FINAL parked           PARK
   FINAL parked-heading   PARK-HEAD
   FINAL parked-dropping  PARK-DROP
   FINAL ended            SETTLE
   FINAL lost             LOST
;DEFINE


: RECEIVE ( ^call -- )
   {: c :}
   c c MODEL-CALL:RECEIVE @ MATCH receive-rest
      heading OF construct receive-step head-waiting ENDOF
      reading OF construct receive-step waiting ENDOF
      dropping OF construct receive-step drop-waiting ENDOF
   ;MATCH RECEIVE-MACHINE ;

: RECEIVE-READY ( ^call -- )
   {: c :}
   c c MODEL-CALL:RECEIVE @ MATCH receive-rest
      heading OF construct receive-step heading ENDOF
      reading OF construct receive-step reading ENDOF
      dropping OF construct receive-step dropping ENDOF
   ;MATCH RECEIVE-MACHINE ;

\ Settles a call whose receive threw n before the machine ended; 0: the machine
\ settled or parked it.
: LAND-FAULT ( n ^call -- )
   {: code:n c :}
   code 0= if exit then
   code c KEEP-FAULT
   c ENDED-NOW
   c SETTLE ;

\ Sends a begun call's request, or restores its journal hit: out with the
\ transfer armed, held for its window with none, or landed.
FSM:DEFINE SEND-MACHINE ( ^call ) send-step lookup-event
   IN looking  LOOK-UP
      missed    -  >building
      replayed  -  >ended
      faulted   -  >ended
   IN building  BUILD ( build-event )
      built     -  >pacing
      faulted   -  >ended
   IN pacing  PACE-SENSE ( pace-event )
      clear     -  >sending
      short     -  >held
   IN sending  DISPATCH ( dispatch-event )
      armed     -         >out
      faulted   UNCHARGE  >ended
   FINAL out    -
   FINAL held   HOLD
   FINAL ended  LAND
;DEFINE

\ Runs the send machine from the step, keeping each state it reaches.
: SEND-RUN ( send-step ^call -- )
   {: step c :}
   c RECEIPT {: r :}
   step r RECEIPT-SEND !
   begin
      c r RECEIPT-SEND @ SEND-MACHINE-STEP
      swap r RECEIPT-SEND !
   until ;

: NO-CONNECTION ( ^receipt -- )
   {: r :}
   -1 r RECEIPT-CONNECTION !
   0 r RECEIPT-CONNECTS !
   0 r RECEIPT-SENT-BYTES !
   0 r RECEIPT-UPLOADED !
   0 r RECEIPT-RESPONSE-STATUS !
   0 r RECEIPT-VERSION !
   0 r RECEIPT-RECEIVED !
   0 r RECEIPT-FIRST-BYTE !
   0 r RECEIPT-OS-ERRNO !
   r RECEIPT-CAUSE @ 0 VEC:RESIZE ;

\ A send's or a replay's receipt: nothing replayed, failed, still to report,
\ failing its key, asked to wait, ended or connected yet.
: RECEIPT-RESET ( ^call -- )
   {: c :}
   c RECEIPT {: r :}
   false r RECEIPT-REPLAYED !
   0 r RECEIPT-OUTCOME !
   c OUTCOME-TEXT-BUF BUF:CLEAR
   0 r RECEIPT-REPORT !
   construct key-fault none r RECEIPT-KEY-READ !
   0 r RECEIPT-RETRY-AFTER !
   false r RECEIPT-QUOTA-FIRST !
   false r RECEIPT-QUOTA-CLEARED !
   false r RECEIPT-QUOTA-WAITING !
   OPTION:NONE r RECEIPT-ENDING !
   r NO-CONNECTION ;

: SEND-BEGUN ( ^call -- )
   {: c :}
   c RECEIPT-RESET
   c RECEIPT {: r :}
   r RECEIPT-TIER @ r RECEIPT-SENT !
   construct land-step settling c STEP!
   construct send-step looking c SEND-RUN ;


: LANDED? ( ^call -- bool )
   MODEL-CALL:STATE @ MATCH call-state
      idle OF false ENDOF
      prepared OF false ENDOF
      started OF false ENDOF
      landed OF true ENDOF
   ;MATCH ;

: STARTED? ( ^call -- bool )
   MODEL-CALL:STATE @ MATCH call-state
      idle OF false ENDOF
      prepared OF false ENDOF
      started OF true ENDOF
      landed OF false ENDOF
   ;MATCH ;

\ Whether the receipt keeps a run that ended failed.
: FAILED-ENDING? ( ^call -- bool )
   RECEIPT RECEIPT-ENDING @ MATCH option
      none OF false ENDOF
      some OF
         MATCH ending
            cut OF false ENDOF
            cut-unsent OF false ENDOF
            cut-failed OF false ENDOF
            replayed OF false ENDOF
            replay-failed OF false ENDOF
            served OF false ENDOF
            unsent OF false ENDOF
            rejected OF false ENDOF
            failed OF true ENDOF
         ;MATCH
      ENDOF
   ;MATCH ;

\ Whether the send that landed failed with E-TIER at a tier it named, with
\ TIER-RESEND! on and its record kept. Its ending must be failed: a served or
\ rejected send whose journal put threw E-TIER is not sent again.
: TIER-OUT? ( ^call -- bool )
   {: c :}
   c FAILED-ENDING?
   c RECEIPT RECEIPT-OUTCOME @ E-TIER = and
   c MODEL-CALL:TIER-RESEND @ and
   c TIER$ STR:LEN 0<> and
   c LEDGER LEDGER-FAULT @ 0= and ;

\ A send TIER-OUT? accepts is halted instead while a halt of its starter is
\ pending, a halt served there (TASK:HALT-DUE?), so no request is sent before
\ RECEIVE-STARTED's HALT-UNWIND serves it.
: TIER-SENSE ( ^call -- tier-event )
   TIER-OUT? 0= if construct tier-event settled exit then
   TASK:HALT-DUE? if construct tier-event halted exit then
   construct tier-event tier-out ;

\ A resend's ledger: nothing dispatched, no call id, recorder fault, failed
\ step, throttle or hold yet, no HTTP status, and timed from here until it is
\ dispatched; whether the call has a record is kept.
: LEDGER-RESET ( ^call -- )
   {: c :}
   0 c MODEL-CALL:HTTP-STATUS !
   c LEDGER {: l :}
   false l LEDGER-DISPATCHED !
   TIME:MONO-NS l LEDGER-STARTED-NS !
   EPOCH-MS l LEDGER-STARTED-AT !
   0 l LEDGER-CALL-ID !
   0 l LEDGER-FAULT !
   c RECORD-TEXT-BUF BUF:CLEAR
   0 l LEDGER-TRANSPORT !
   false l LEDGER-THROTTLED !
   0 l LEDGER-HELD-MS ! ;

\ Ends a landed call whose resend never began, given the ms it was held for
\ its window, its fault and whether it was cancelled; one with a record
\ (RECORDS?) is recorded so, as a send that never went out: its receipt holds
\ no connection, so neither the record nor the log line reports the previous
\ send's first byte, bytes or status.
: UNBEGUN-RECORD ( n n bool ^call -- )
   {: held:n code:n cancelled:bool c :}
   0 c MODEL-CALL:HTTP-STATUS !
   c RECEIPT NO-CONNECTION
   false c LEDGER LEDGER-DISPATCHED !
   false c LEDGER LEDGER-THROTTLED !
   held c LEDGER LEDGER-HELD-MS !
   c CLEAR-SERVED-BY
   c RESET-USAGE
   TIME:MONO-NS EPOCH-MS {: now:n at:n :}
   now c LEDGER LEDGER-STARTED-NS !
   at c LEDGER LEDGER-STARTED-AT !
   now c LEDGER LEDGER-ENDED-NS !
   code cancelled c END-LEDGER
   construct land-step recording c STEP!
   c ACCOUNT ;

\ Ends a call a stop or CANCEL kept from being resent, E-CANCELLED stored by
\ RESEND-LOCKED.
: CANCEL-RECORD ( ^call -- )
   {: c :}
   0 E-CANCELLED true c UNBEGUN-RECORD ;

\ Ends a call whose resend faulted as it began, the fault stored as its
\ outcome by BEGIN-EVENT.
: FAULT-RECORD ( ^call -- )
   {: c :}
   0 c RECEIPT RECEIPT-OUTCOME @ false c UNBEGUN-RECORD ;

\ How beginning a landed call's next send went, its fault n, run in the gate
\ hold that begins it: begun; rejected, E-CANCELLED, which RESEND-LOCKED
\ stored as its outcome for a stop or CANCEL since the send landed; else
\ faulted, the call landed with n stored here as its outcome and no ending,
\ so a CANCEL once the gate is released finds it out of REST-OUT?'s and
\ TIER-OUT?'s class.
: BEGIN-EVENT ( n ^call -- begin-event )
   {: code:n c :}
   code 0= if construct begin-event begun exit then
   code E-CANCELLED = if construct begin-event rejected exit then
   code c OUTCOME!
   OPTION:NONE c RECEIPT RECEIPT-ENDING !
   construct begin-event faulted ;

\ Runs begin on a landed call under its gate, as BEGIN-GATED does, and
\ answers its BEGIN-EVENT from the same hold. A closed call is E-STATE: it
\ has no gate or receipt to store in.
: BEGIN-AGAIN ( ^call [ ^call -- ^call ] -- begin-event )
   {: c begin :}
   c REQUIRE-OPEN
   c MODEL-CALL:GATE @ TASK:WAIT-SEM
   [: c begin catch nip
      c BEGIN-EVENT ;]
   [: c MODEL-CALL:GATE @ TASK:SIGNAL-SEM ;] finally ;

\ Begins a landed call that ended E-TIER again under its gate.
: TIER-STANDARD ( ^call -- begin-event )
   [: RESEND-LOCKED ;] BEGIN-AGAIN ;

\ Sends the begun call's request again under its label and purpose entry,
\ naming no tier: the send reads that from the state, so the state moves
\ first.
: SEND-STANDARD ( ^call -- )
   {: c :}
   construct tier-step standard c RECEIPT RECEIPT-TIER !
   c LEDGER-RESET
   c SEND-BEGUN ;

\ Sends a call that ended E-TIER once more with no tier. A stop or CANCEL
\ since the send landed lands the call E-CANCELLED with its cancelled record;
\ a halt of its starter due there leaves it landed with that send's outcome,
\ and a fault beginning it with the fault and its record. The landed send's
\ line, a warning, is written when the machine decides to send again, and
\ stands when the send is then kept from going. Stepped each time a send of
\ the call has landed and been recorded.
FSM:DEFINE TIER-MACHINE ( ^call ) tier-step tier-event
   IN preferred  TIER-SENSE
      settled   -            >done
      tier-out  TIER-REPORT  >resuming
      halted    -            >done
   IN resuming  TIER-STANDARD ( begin-event )
      begun    SEND-STANDARD  >standard
      rejected  CANCEL-RECORD  >done
      faulted  FAULT-RECORD   >done
   IN standard  TIER-SENSE
      settled   -  >done
      tier-out  -  >done
      halted    -  >done
   FINAL done  -
;DEFINE

: TIER-MOVE ( ^call -- )
   {: c :}
   c RECEIPT {: r :}
   c r RECEIPT-TIER @ TIER-MACHINE-STEP drop
   r RECEIPT-TIER ! ;

: TIER-RESUMING? ( ^call -- bool )
   RECEIPT RECEIPT-TIER @ MATCH tier-step
      preferred OF false ENDOF
      resuming OF true ENDOF
      standard OF false ENDOF
      done OF false ENDOF
   ;MATCH ;

\ Steps a landed call's tier machine, and once more when it resumes, keeping
\ its next state until START-LEDGER begins the next call: a resend leaves the
\ call started, or landed on a journal hit or a failed dispatch.
: TIER-STEP ( ^call -- )
   {: c :}
   c LANDED? 0= if exit then
   c TIER-MOVE
   c TIER-RESUMING? if c TIER-MOVE then ;

public

\ Whether fault n of the call is one RESEND-WAIT! rests. One that clears
\ without a person (CLEARS?): the provider away (E-UNAVAILABLE), a lost
\ transfer, one that timed out before its request was sent whole or a cut
\ stream (E-TRANSPORT), or the key store not answering for now
\ (SECRET:E-UNAVAILABLE) at the key read at dispatch. Or a refusal of the
\ key a person clears, whose rest line says so: a key the provider rejected (E-KEY), which rests until the store
\ holds another when the provider does not know it, or the key store refusing
\ the read (SECRET:E-ACCESS). Any other fault ends the call at once with its
\ line, among them a missing, empty or non-printable key (E-KEY), the key
\ store's SECRET:E-CONFIG, and a transfer that failed other than by being
\ lost (E-TRANSPORT whose curl code is not CURL:LOST?). A send whose reply did
\ not end within its bound once its request was sent whole (E-TIMEOUT) is not
\ sent again.
: RESENDS? ( n ^call -- bool )
   {: code:n c :}
   code E-QUOTA = if false exit then code c CLEARS? code c PERSON-CLEARS? or ;

\ The TIME:MONO-NS at which a resting call is sent again, or one waiting for
\ another key looks at the store's again, or a held one senses its window
\ again, 0 when the call is none of these.
: RESEND-DUE ( ^call -- n )
   {: c :}
   c REQUIRE-OPEN
   c RECEIPT RECEIPT-DUE @ ;

\ Whether the provider refused a key of the last call as one it does not know
\ (coded invalid_api_key, or a 401 with no code) and the store still holds the
\ last such key. A program that sends the work again by itself, in a new call,
\ asks this first, on the starter's task: that key would be refused again. It
\ reads the store, throws what the read throws, and may take the CURL loop's
\ hint for another call, so a task that drives calls SERVEs each again before
\ it TASK:WAITs. False, with no read, before a refusal, so for a call never
\ started, and while a transfer is out.
: KEY-REFUSED? ( ^call -- bool )
   {: c :}
   c RECEIPT RECEIPT-REFUSED @ 0= if false exit then
   \ The digest of the key a transfer carries is kept until its reply.
   c STARTED? c RECEIPT RECEIPT-DUE @ 0= and if false exit then
   \ A halt in the read wipes the header line too.
   [: c KEY-LOAD if c KEY-DIGEST c READ-REFUSED? else false then ;]
   [: c HEADER-WIPE ;] finally ;

private

\ Whether a stop or CANCEL was asked for, read under the call's gate.
: STOP-ASKED? ( ^call -- bool )
   {: c :}
   c MODEL-CALL:GATE @ TASK:WAIT-SEM
   [: c MODEL-CALL:STOPPED @ c MODEL-CALL:CANCELLED @ or ;]
   [: c MODEL-CALL:GATE @ TASK:SIGNAL-SEM ;] finally ;

\ Whether a run that ended so may rest: a send that failed once its request
\ left, or went unsent in its key read. A served or rejected send whose journal
\ put failed, a replay, a failed journal lookup and a cut run do not.
: ENDING-RESTS? ( ending ^call -- bool )
   {: e c :}
   e MATCH ending
      cut OF false ENDOF
      cut-unsent OF false ENDOF
      cut-failed OF false ENDOF
      replayed OF false ENDOF
      replay-failed OF false ENDOF
      served OF false ENDOF
      unsent OF c KEY-FAILED? ENDOF
      rejected OF false ENDOF
      failed OF true ENDOF
   ;MATCH ;

: RESTING-ENDING? ( ^call -- bool )
   {: c :}
   c RECEIPT RECEIPT-ENDING @ MATCH option
      none OF false ENDOF
      some OF c ENDING-RESTS? ENDOF
   ;MATCH ;

\ Whether a landed send rests with RESEND-WAIT! on: its ending may rest, its
\ fault is in RESENDS?'s class, and its record is kept. A failed ending has no
\ SECRET fault: the key read and the journal lookup, where one arises, leave
\ the send unsent, and ENDING-RESTS? rests that only with KEY-FAILED?.
: REST-OUT? ( ^call -- bool )
   {: c :}
   c MODEL-CALL:RESEND-WAIT @ 0<>
   c RESTING-ENDING? and
   c RECEIPT RECEIPT-OUTCOME @ c RESENDS? and
   c LEDGER LEDGER-FAULT @ 0= and ;

\ Whether a stop or CANCEL marked the landed send to keep it from being sent
\ again (CANCEL-LOCKED), read under the call's gate. A send a CANCEL cut is
\ E-CANCELLED already, and so is one a cancelled resend began.
: CANCEL-KEPT? ( ^call -- bool )
   {: c :}
   c MODEL-CALL:GATE @ TASK:WAIT-SEM
   [: c MODEL-CALL:CANCELLED @ ;]
   [: c MODEL-CALL:GATE @ TASK:SIGNAL-SEM ;] finally
   c RECEIPT RECEIPT-OUTCOME @ E-CANCELLED <> and ;

\ A CANCEL's mark binds before REST-OUT?, which a recorder fault clears; an
\ unmarked stop (REQUEST-LAST's of a send in flight) stops only in the class.
: SENT-SENSE ( ^call -- sent-event )
   {: c :}
   c HELD-SEND? if construct sent-event held exit then
   c CANCEL-KEPT? if construct sent-event stopped exit then
   c REST-OUT? 0= if construct sent-event settled exit then
   c STOP-ASKED? if construct sent-event stopped exit then
   construct sent-event outside ;

\ The first rest's ms doubled n times, at most RESEND-WAIT!'s.
: DOUBLED-REST ( n ^call -- n )
   {: n:n c :}
   FIRST-REST-MS n DOUBLINGS-MAX min lshift
   c MODEL-CALL:RESEND-WAIT @ min ;

\ The most ms the next rest's random part takes.
: REST-BOUND ( ^call -- n )
   dup RECEIPT RECEIPT-RESENDS @ swap DOUBLED-REST ;

\ A random ms of 0 to the bound; the bound, a legal rest, when the draw
\ fails (E-FILL), whose stated text this drops.
: JITTER ( n -- n )
   {: bound:n :}
   [: ENTROPY:RANDOM ;] catch {: drawn code:n :}
   code 0= if drawn 1 rshift bound 1+ mod exit then
   code ENTROPY:E-FILL = if bound exit then
   code throw ;

\ Writes the send's line, naming the rest, and starts the call again under
\ its gate with no transfer until it is due.
: BEGIN-REST ( ^call -- )
   {: c :}
   c RECEIPT {: r :}
   r RECEIPT-RETRY-AFTER @ RETRY-SECONDS-MAX min 1000 *
   c REST-BOUND JITTER + {: ms:n :}
   1 r RECEIPT-RESENDS +!
   ms r RECEIPT-RESTED +!
   0 r RECEIPT-LOOKS !
   1 r RECEIPT-BEGUN +!
   r RECEIPT-REPORT @ {: code:n :}
   code 0<> if 0 r RECEIPT-REPORT ! ms code c REST-REPORT then
   TIME:MONO-NS ms TIME:NS-PER-MS * + {: due:n :}
   c MODEL-CALL:GATE @ TASK:WAIT-SEM
   [: due r RECEIPT-DUE !
      construct call-state started c MODEL-CALL:STATE ! ;]
   [: c MODEL-CALL:GATE @ TASK:SIGNAL-SEM ;] finally ;

\ Whether the call waits for another key than the store holds. A read that
\ throws answers no, and its code, a stop hook's included, is the resend's
\ (LOOK-THROW). The read may wait and take the CURL loop's hint, so it counts as
\ begun and SERVE posts the park.
: KEY-AWAITED? ( ^call -- bool )
   {: c :}
   c RECEIPT RECEIPT-LOOK-FAULT @ 0<> if false exit then
   1 c RECEIPT RECEIPT-BEGUN +!
   [: c KEY-REFUSED? ;] catch {: same code:n :}
   code 0= if same exit then
   code c RECEIPT RECEIPT-LOOK-FAULT !
   false ;

\ Moves a rest's due to the call's next look at the key. Nothing is sent then,
\ so the wait takes no random part.
: LOOK-LATER ( ^call -- )
   {: c :}
   c RECEIPT {: r :}
   r RECEIPT-LOOKS @ c DOUBLED-REST {: ms:n :}
   1 r RECEIPT-LOOKS +!
   ms r RECEIPT-RESTED +!
   TIME:MONO-NS ms TIME:NS-PER-MS * + {: due:n :}
   c MODEL-CALL:GATE @ TASK:WAIT-SEM
   [: due r RECEIPT-DUE ! ;]
   [: c MODEL-CALL:GATE @ TASK:SIGNAL-SEM ;] finally ;

: DUE-SENSE ( ^call -- rest-event )
   {: c :}
   c STOP-ASKED? if construct rest-event stopped exit then
   TIME:MONO-NS c RECEIPT RECEIPT-DUE @ - 0< if
      construct rest-event early exit
   then
   construct rest-event due ;

\ DUE-SENSE, but early again, the due moved on, while the call waits for
\ another key.
: REST-SENSE ( ^call -- rest-event )
   {: c :}
   c DUE-SENSE MATCH rest-event
      early OF construct rest-event early ENDOF
      due OF c KEY-AWAITED? if c LOOK-LATER construct rest-event early
         else construct rest-event due then ENDOF
      stopped OF construct rest-event stopped ENDOF
   ;MATCH ;

\ Ends a rest or a hold under the gate: the call lands as its send left it.
: REST-END-LOCKED ( ^call -- ^call )
   {: c :}
   0 c RECEIPT RECEIPT-DUE !
   construct call-state landed c MODEL-CALL:STATE !
   c ;

\ Begins the resend: RESEND-LOCKED makes a stop or CANCEL during the rest
\ E-CANCELLED.
: RESUME-LOCKED ( ^call -- ^call ) REST-END-LOCKED RESEND-LOCKED ;

\ Lands E-CANCELLED, with n ms held for its window, a call a stop or CANCEL
\ kept from being sent again, after the line its send keeps, if any. The
\ outcome is stored in the gate hold that lands it, so a CANCEL once it is
\ released finds it.
: LAND-STOPPED ( n ^call -- )
   {: held:n c :}
   c REPORT-SENT
   c PROBE-DROP
   c MODEL-CALL:GATE @ TASK:WAIT-SEM
   [: c REST-END-LOCKED LAND-CUT ;]
   [: c MODEL-CALL:GATE @ TASK:SIGNAL-SEM ;] finally
   held E-CANCELLED true c UNBEGUN-RECORD ;

\ Lands a call stopped as its send landed or while it rests, never held.
: LAND-CANCELLED ( ^call -- ) 0 swap LAND-STOPPED ;

\ Lands a held call, held for its window until now, its earlier holds
\ included.
: LAND-HELD ( ^call -- )
   {: c :}
   c HOLD-MS c LEDGER LEDGER-HELD-MS @ +
   c LAND-STOPPED ;

\ Serves a halt of the starter pending here, where PAUSE would serve it,
\ before a due rest's resend begins: the throw leaves the call resting.
: SERVE-HALT ( ^call -- ) drop 0 TASK:HALT-UNWIND ;

\ Begins a resting call's resend under its gate: RESUME-LOCKED ends the rest
\ and rejects a stop or CANCEL since the rest was sensed.
: RESEND ( ^call -- begin-event ) [: RESUME-LOCKED ;] BEGIN-AGAIN ;

\ Sends a begun resend's kept request again at the tier its last send went
\ out at, as SEND-STANDARD sends the tier machine's own.
: SEND-AGAIN ( ^call -- )
   {: c :}
   c RECEIPT {: r :}
   r RECEIPT-SENT @ r RECEIPT-TIER !
   c LEDGER-RESET
   c SEND-BEGUN ;

: HOLD-SENSE ( ^call -- hold-event )
   {: c :}
   c STOP-ASKED? if construct hold-event stopped exit then
   c ROOM-TAKEN? if construct hold-event clear exit then
   construct hold-event short ;

\ The line of a held send as its hold ends: the ms this hold lasted, the
\ tokens it charged and its window.
: HELD-REPORT ( n ^call -- )
   {: ms:n c :}
   c WINDOW-SHOWN drop {: tk-left:n tk-limit:n rq-left:n rq-limit:n :}
   LOG:INFO s" model" LOG:LINE
   c NOTE$ {: note:str :}
   note STR:LEN 0<> if note LOG:TEXT+ s" : " LOG:TEXT+ then
   c SENT-MODEL$ LOG:TEXT+ s"  held for its window in " LOG:TEXT+
   ms LOG:INT+
   s"  ms, " LOG:TEXT+
   c RECEIPT RECEIPT-CHARGE CHARGE-TOKENS @ LOG:INT+ s"  tokens" LOG:TEXT+
   s" , " tk-left tk-limit rq-left rq-limit METERS+
   LOG:;LINE ;

\ Ends a send's hold once HOLD-SENSE took its charge, after its line; a
\ pending halt of its starter is served first, the charge given back. The
\ send gives back its charge, then is built and paced again: charged to the
\ window of the tier it names, held again without room.
: SEND-HELD ( ^call -- )
   {: c :}
   TASK:HALT-DUE? if c UNCHARGE c PROBE-DROP 0 TASK:HALT-UNWIND then
   c MODEL-CALL:GATE @ TASK:WAIT-SEM
   [: 0 c RECEIPT RECEIPT-DUE ! ;]
   [: c MODEL-CALL:GATE @ TASK:SIGNAL-SEM ;] finally
   c HOLD-MS {: ms:n :}
   ms c LEDGER LEDGER-HELD-MS +!
   ms c HELD-REPORT
   1 c RECEIPT RECEIPT-BEGUN +!
   c UNCHARGE
   construct send-step building c SEND-RUN ;

\ Rests a send that failed in RESENDS?'s class, for want of the provider, the
\ transport, the key or its store, and sends it again when due,
\ until it is settled or stopped. A rest past its due is early again while the
\ store holds the key the provider refused the call: nothing is sent, and its
\ due moves on.
\ A stop or CANCEL that keeps a send from being sent again, before the rest
\ or during it, lands the call E-CANCELLED, with a cancelled record when the
\ call has a record (RECORDS?). A rest just begun is sensed once more, so one
\ that came after the send was sensed and before the rest's start was
\ published lands it in that step; a due one is sent at the next step, a halt
\ of its starter due there served first. That step alone looks at the key: a
\ fault of a look here would be the send's there, though the store may answer
\ again by then. A fault beginning the resend becomes
\ its outcome, recorded when the call has a record (FAULT-RECORD), and is
\ sensed as a landed send's. A send its window held waits, started with no
\ transfer, until the window has room for it, then is built and paced again
\ (SEND-HELD); a stop or CANCEL first lands it E-CANCELLED with the ms it was
\ held.
\ Stepped after ACCOUNT and the tier machine, so it senses a settled send.
FSM:DEFINE RESEND-MACHINE ( ^call ) resend-step sent-event
   IN sending  SENT-SENSE
      settled  REPORT-SENT     >done
      outside  BEGIN-REST      >begun
      stopped  LAND-CANCELLED  >done
      held     -               >held
   IN begun    DUE-SENSE ( rest-event )
      early    -               >resting
      due      -               >resting
      stopped  LAND-CANCELLED  >done
   IN resting  REST-SENSE ( rest-event )
      early    -               >resting
      due      SERVE-HALT      >resuming
      stopped  LAND-CANCELLED  >done
   IN resuming  RESEND ( begin-event )
      begun    SEND-AGAIN      >sending
      rejected  CANCEL-RECORD   >done
      faulted  FAULT-RECORD    >sending
   IN held  HOLD-SENSE ( hold-event )
      short    -               >held
      clear    SEND-HELD       >sending
      stopped  LAND-HELD       >done
   FINAL done  -
;DEFINE

\ A held send rests as a resting call does: started with no transfer until
\ its due.
: RESTING? ( ^call -- bool )
   RECEIPT RECEIPT-RESEND @ MATCH resend-step
      sending OF false ENDOF
      begun OF true ENDOF
      resting OF true ENDOF
      resuming OF false ENDOF
      held OF true ENDOF
      done OF false ENDOF
   ;MATCH ;

: BEGUN? ( ^call -- bool )
   RECEIPT RECEIPT-RESEND @ MATCH resend-step
      sending OF false ENDOF
      begun OF true ENDOF
      resting OF false ENDOF
      resuming OF false ENDOF
      held OF false ENDOF
      done OF false ENDOF
   ;MATCH ;

: RESUMING? ( ^call -- bool )
   RECEIPT RECEIPT-RESEND @ MATCH resend-step
      sending OF false ENDOF
      begun OF false ENDOF
      resting OF false ENDOF
      resuming OF true ENDOF
      held OF false ENDOF
      done OF false ENDOF
   ;MATCH ;

\ Whether the machine is sending and its send has landed or is held.
: SENT? ( ^call -- bool )
   {: c :}
   c LANDED? c HELD-SEND? or 0= if false exit then
   c SENDING? ;

\ Whether the tier machine is to send the landed send again. Resuming, TIER$ is
\ empty, so it reads the outcome, E-TIER from TIER-SENSE to its begin's hold.
: TIER-NEXT? ( ^call -- bool )
   {: c :}
   c RECEIPT RECEIPT-TIER @ MATCH tier-step
      preferred OF c TIER-OUT? ENDOF
      resuming OF c RECEIPT RECEIPT-OUTCOME @ E-TIER = ENDOF
      standard OF false ENDOF
      done OF false ENDOF
   ;MATCH ;

\ Whether a landed send not yet sensed is to be sent again: by a rest, or by
\ the tier machine. A resend that lands at once, or whose begin faulted,
\ leaves the machine resuming until RESEND-MOVE stores sending outside the
\ gate, so it reads REST-OUT? as sending does; a held send whose dispatch
\ landed at once leaves it held, read as sending. Only LAND-STOPPED lands a
\ call resting or held, and RESEND's rejected begin one resuming, each
\ E-CANCELLED, which CANCEL-LOCKED's own check marks. Read under the call's
\ gate.
: RESEND-NEXT? ( ^call -- bool )
   {: c :}
   c RECEIPT RECEIPT-RESEND @ MATCH resend-step
      sending OF c REST-OUT? c TIER-NEXT? or ENDOF
      begun OF false ENDOF
      resting OF false ENDOF
      resuming OF c REST-OUT? ENDOF
      held OF c REST-OUT? c TIER-NEXT? or ENDOF
      done OF false ENDOF
   ;MATCH ;

\ Whether the resend machine has yet to sense the landed send: sending, or
\ resuming or held while a send that landed at once waits for RESEND-MOVE.
: UNSENSED? ( ^call -- bool )
   RECEIPT RECEIPT-RESEND @ MATCH resend-step
      sending OF true ENDOF
      begun OF false ENDOF
      resting OF false ENDOF
      resuming OF true ENDOF
      held OF true ENDOF
      done OF false ENDOF
   ;MATCH ;

\ Marks a started call cancelled and cuts its transfer. A landed send not yet
\ sensed (UNSENSED?) keeps its mark, and one still to be sent again
\ (RESEND-NEXT?, a resend landed at once included) is marked: LAND-CUT makes
\ a send cut as it landed E-CANCELLED, and SENT-SENSE, RESEND-LOCKED or the
\ rest it begins reads any other's mark, landing the call E-CANCELLED. A
\ landed call whose outcome is E-CANCELLED is marked too; CANCEL-KEPT?
\ passes over it, so no second cancelled record follows. Any other call's
\ mark is cleared, so the flag says whether the call ends E-CANCELLED.
: CANCEL-LOCKED ( ^call -- ^call )
   {: c :}
   c MODEL-CALL:STATE @ MATCH call-state
      idle OF false c MODEL-CALL:CANCELLED ! ENDOF
      prepared OF false c MODEL-CALL:CANCELLED ! ENDOF
      started OF
         true c MODEL-CALL:CANCELLED !
         c MODEL-CALL:TRANSPORT @ MATCH option
            none OF ENDOF
            some OF OPTION:NONE c MODEL-CALL:TRANSPORT ! CURL:CANCEL ENDOF
         ;MATCH
      ENDOF
      landed OF
         c UNSENSED? c MODEL-CALL:CANCELLED @ and
         c RESEND-NEXT? or
         c RECEIPT RECEIPT-OUTCOME @ E-CANCELLED = or
         c MODEL-CALL:CANCELLED !
      ENDOF
   ;MATCH
   c ;

: STOP-LOCKED ( ^call -- ^call )
   {: c :}
   true c MODEL-CALL:STOPPED !
   c CANCEL-LOCKED ;

\ STOP-LOCKED without the cut: a started call is left unmarked, so a send
\ already out keeps its own outcome unless it would be sent again.
: LAST-LOCKED ( ^call -- ^call )
   {: c :}
   true c MODEL-CALL:STOPPED !
   c STARTED? if c exit then
   c CANCEL-LOCKED ;

: RESEND-MOVE ( ^call -- )
   {: c :}
   c RECEIPT {: r :}
   c r RECEIPT-RESEND @ RESEND-MACHINE-STEP drop
   r RECEIPT-RESEND ! ;

\ Moves the resend machine: a rest sensed, a due one's resend begun, a landed
\ send sensed, a resend landed at once included, then the rest it began.
: RESEND-STEP ( ^call -- )
   {: c :}
   c RESTING? if c RESEND-MOVE then
   c RESUMING? if c RESEND-MOVE then
   c SENT? if c RESEND-MOVE then
   c BEGUN? if c RESEND-MOVE then ;

\ Parks AWAIT's task until a resting or held call is due or a hint wakes it,
\ first answering a stop CURL's loop heard (CURL:STOP-ASK), whose throw
\ leaves the call resting or held.
: REST-PARK ( ^call -- )
   {: c :}
   c RESTING? 0= if exit then
   c STOP-ASKED? if exit then
   CURL:STOP-ASK
   c RECEIPT RECEIPT-DUE @ TIME:LEFT {: left:ms :}
   left MS>N 0= if exit then
   left TASK:WAIT-MS drop ;

CAST: N>TASK ( n -- ^n )

\ Posts the park of the task that started the call.
: WAKE-STARTER ( ^call -- )
   MODEL-CALL:STARTER @ N>TASK TASK:WAKE ;

: BEGIN-SEND ( ^call -- ) dup BEGIN-CALL dup SEND-BEGUN RESEND-STEP ;


\ A chat AWAIT ended without a fault has used its finished input; a chat that
\ ended in a fault keeps it for the next START or CHAT to send again.
: USED ( ^call -- )
   {: c :}
   c MODEL-CALL:CHAT-INPUT @ MATCH input-state
      none OF ENDOF
      building OF ENDOF
      broken OF ENDOF
      finished OF construct input-state none c MODEL-CALL:CHAT-INPUT ! ENDOF
   ;MATCH ;


\ The starter is a TCB, as CURL's record owner is: a later task on that TCB
\ passes, and the main thread's null TCB is a starter like any other.
: REQUIRE-STARTER ( ^call -- )
   MODEL-CALL:STARTER @ TASK:SELF-N <> if E-STATE throw then ;


: RECEIVE-CAUGHT ( [ ^call -- ^call ] ^call -- )
   {: receive c :}
   c receive catch {: code:n :} drop code c LAND-FAULT ;


\ Deferred, a halt pending at the receive's take settles the call instead of
\ unwinding out of the take.
: RECEIVE-ONCE ( [ ^call -- ^call ] ^call -- )
   {: receive c :}
   TASK:DEFER-ENTER
   receive c [: RECEIVE-CAUGHT ;] [: TASK:DEFER-LEAVE ;] finally
   c ACCOUNT
   c TIER-STEP ;

\ STARTED? and RESTING? come first: a landed or resting call has no handle.
: READ-ANSWERED? ( ^call -- bool )
   {: c :}
   c STARTED? 0= if false exit then
   c RESTING? if false exit then
   c CALL-HANDLE CURL:NEXT-READY? ;

\ A resend here whose transfer ended, holding nothing, before ARM has its read
\ answered at once with no hint to follow, so the loop takes it here.
: RECEIVE-STARTED ( [ ^call -- ^call ] ^call -- )
   {: receive c :}
   c REQUIRE-STARTER
   c RESTING? 0= if receive c RECEIVE-ONCE then
   c RESEND-STEP
   begin c READ-ANSWERED? while
      receive c RECEIVE-ONCE
      c RESEND-STEP
   repeat
   0 TASK:HALT-UNWIND ;

\ Releases the call's gate, then wakes its starter if the due read under the
\ gate shows the call resting or registered as a quota waiter.
: GATE-WAKE ( ^call -- )
   {: c :}
   c RECEIPT {: r :}
   r RECEIPT-DUE @ 0<> r RECEIPT-QUOTA-WAITING @ or
   c MODEL-CALL:GATE @ TASK:SIGNAL-SEM
   if c WAKE-STARTER then ;

: STOP-GATED ( ^call [ ^call -- ^call ] -- )
   {: c stop :}
   c REQUIRE-OPEN
   c MODEL-CALL:GATE @ TASK:WAIT-SEM
   [: c stop catch nip
      dup 0<> over CURL:E-STATE <> and if throw then drop ;]
   [: c GATE-WAKE ;] finally ;

\ Registers the idle caller while it parks; GATE-WAKE then reaches it
\ on REQUEST-STOP or REQUEST-LAST, without changing RESEND-DUE.
: QUOTA-WAITING ( bool ^call -- ) {: on:bool c :}
   c MODEL-CALL:GATE @ TASK:WAIT-SEM
   [: on c RECEIPT RECEIPT-QUOTA-WAITING ! ;]
   [: c MODEL-CALL:GATE @ TASK:SIGNAL-SEM ;] finally ;

: QUOTA-PARKED ( ^call -- ) {: c :}
   begin
      0 TASK:HALT-UNWIND  CURL:STOP-ASK
      c STOP-ASKED? if E-CANCELLED throw then
      c QUOTA-REST-MS dup 0 > while >MS TASK:WAIT-MS drop
   repeat drop ;

public

\ Waits on the idle caller's quota result until eligible, stopped or halted.
\ Neither sends a request nor changes its retained input.
: QUOTA-WAIT ( ^call -- ) {: c :}
   c REQUIRE-OPEN  c REQUIRE-STARTER
   c MODEL-CALL:STATE @ MATCH call-state
      idle OF ENDOF
      prepared OF E-STATE throw ENDOF
      started OF E-STATE throw ENDOF
      landed OF E-STATE throw ENDOF
   ;MATCH
   c RECEIPT RECEIPT-OUTCOME @ E-QUOTA <> if E-STATE throw then
   [: true c QUOTA-WAITING  c QUOTA-PARKED ;]
   [: false c QUOTA-WAITING ;] finally ;

public

\ Makes a started call end E-CANCELLED, cutting any transfer at once, unknown
\ to the provider, which may bill it; answers whether it ends E-CANCELLED,
\ which a journal put a halt cut can still change by failing when AWAIT or
\ CLOSE runs it again.
: CANCEL ( ^call -- bool )
   {: c :}
   c REQUIRE-OPEN
   c MODEL-CALL:GATE @ TASK:WAIT-SEM
   [: c ['] CANCEL-LOCKED catch nip
      dup 0<> over CURL:E-STATE <> and if throw then drop
      c MODEL-CALL:CANCELLED @ ;]
   [: c GATE-WAKE ;] finally ;

: REQUEST-STOP ( ^call -- ) [: STOP-LOCKED ;] STOP-GATED ;

\ Stops the call but cuts no transfer: no request of it leaves after this;
\ one out lands with its outcome, E-CANCELLED where it would be sent again.
: REQUEST-LAST ( ^call -- ) [: LAST-LOCKED ;] STOP-GATED ;

\ Sends the chat request JOURNAL-INPUT$ finished, else the one built since
\ PARTS-RESET; a fault before the call begins is thrown, a later one AWAIT's.
\ A request a failed chat kept is sent again, its body and journal input built
\ from the settings and pending purpose then in force: the first try's when
\ neither changed.
: START ( ^call -- )
   {: c :}
   c TAKE-PREPARED {: ready:bool :}
   construct call-result none c MODEL-CALL:RESULT !
   c CLEAR-COUNTS
   c START-LEDGER
   c REQUIRE-GOING
   ready 0= if
      c MODEL-CALL:JOURNAL-READY @ if
         c PREP-JOURNAL-CHAT
      else
         c CHECK-CHAT
         c FINISH-INPUT
      then
   then
   construct call-kind chat c MODEL-CALL:KIND !
   true c LEDGER LEDGER-REQUEST-HELD !
   c BEGIN-SEND
   c WAKE-STARTER ;

\ Sends the embed request as START sends a chat's.
: START-EMBED ( ^call -- )
   {: c :}
   c UNPREPARE drop
   construct call-result none c MODEL-CALL:RESULT !
   c CLEAR-COUNTS
   c START-LEDGER
   c REQUIRE-GOING
   c MODEL-CALL:JOURNAL-READY @ if c PREP-JOURNAL-EMBED else c CHECK-EMBED then
   construct call-kind embed c MODEL-CALL:KIND !
   c BEGIN-SEND
   c WAKE-STARTER ;

\ Takes what a started call's transfer holds without waiting for more and
\ answers whether the call landed, as a landed call has; AWAIT ends it. A take
\ that faults gives the transfer up and waits until the loop leaves it. On the
\ main thread of a program that answers stops, a take runs PROCESS:STOP when
\ CURL's loop heard one, and a code it throws is the take's fault: SERVE lands
\ the call with it rather than throw it, so the code reaches the caller only
\ at that call's AWAIT. A resting call answers false, and is sent again by the
\ SERVE that finds it due, unless the store still holds the key the provider
\ refused it; a held one, by the SERVE that finds its window with room for it.
: SERVE ( ^call -- bool )
   {: c :}
   c REQUIRE-OPEN
   c RECEIPT RECEIPT-BEGUN @ {: begun:n :}
   c MODEL-CALL:STATE @ MATCH call-state
      idle OF E-STATE throw ENDOF
      prepared OF E-STATE throw ENDOF
      started OF [: dup RECEIVE-READY ;] c RECEIVE-STARTED ENDOF
      landed OF ENDOF
   ;MATCH
   c MODEL-CALL:STATE @ MATCH call-state
      idle OF E-STATE throw ENDOF
      prepared OF E-STATE throw ENDOF
      started OF
         c RECEIPT RECEIPT-BEGUN @ begun <> if c WAKE-STARTER then
         false
      ENDOF
      landed OF true ENDOF
   ;MATCH ;

private

\ Receives and rests a started call until it lands.
: LANDS ( ^call -- )
   {: c :}
   begin c STARTED? while
      [: dup RECEIVE ;] c RECEIVE-STARTED
      c REST-PARK
   repeat ;

\ A call whose rest or hold a stop hook's throw n ended: CANCELled, it lands
\ E-CANCELLED and is made idle, then n is thrown on with its text. A throw
\ while it settles passes in its place.
: REST-THREW ( n ^call -- )
   {: code:n c :}
   code REASON:KEEP {: kept :}
   [: c CANCEL drop  c LANDS  c IDLE! ;] catch {: rc:n :}
   rc 0= if kept code REASON:THROW-KEPT then
   kept MATCH nullable
      none OF ENDOF
      some OF VEC:DELETE ENDOF
   ;MATCH
   rc throw ;

public

\ Waits for a started call to land, makes it idle and throws its fault, else
\ keeps its result for CONTENT$, OUTPUT$ or VECTOR@. A count keeps its finished
\ input for the next CHAT or START and leaves no result; a compaction keeps its
\ window as the next request's input and leaves no result. A chat uses its
\ finished input up only when it ends without a fault: one that faults keeps
\ it, as a count, a compaction and an embed keep theirs, and PURPOSE! then
\ START or CHAT sends it again. It waits through a resend TIER-RESEND! makes,
\ and through each rest RESEND-WAIT! makes or hold PACE! makes, parked until
\ it is due or a CANCEL or stop wakes it. A landed call first runs the
\ recorder and journal put a halt cut. On the main thread of a program that
\ answers stops (PROCESS:STOP-FD), a stop heard while it waits runs
\ PROCESS:STOP, and a code it throws is thrown here with the call idle, its
\ record landed with that code from a transfer and with E-CANCELLED from a
\ rest or hold.
: AWAIT ( ^call -- )
   {: c :}
   c REQUIRE-OPEN
   c MODEL-CALL:STATE @ MATCH call-state
      idle OF E-STATE throw ENDOF
      prepared OF E-STATE throw ENDOF
      started OF ENDOF
      landed OF c ACCOUNT-OWED drop ENDOF
   ;MATCH
   begin c STARTED? while
      [: dup RECEIVE ;] c RECEIVE-STARTED
      [: c REST-PARK ;] catch {: code:n :}
      code 0<> if code c REST-THREW then
   repeat
   c IDLE!
   c OUTCOME-THROW
   c MODEL-CALL:KIND @ MATCH call-kind
      chat OF c USED construct call-result content ENDOF
      embed OF construct call-result vectors ENDOF
      tally OF construct call-result none ENDOF
      compaction OF construct call-result none ENDOF
   ;MATCH c MODEL-CALL:RESULT ! ;

\ Frees the open call, a landed one included, once it has run the recorder
\ and journal put a halt cut, then throws a failure of what it ran; a
\ started one is E-STATE.
: CLOSE ( ^call -- )
   {: c :}
   c REQUIRE-OPEN
   c MODEL-CALL:STATE @ MATCH call-state
      idle OF 0 ENDOF
      prepared OF 0 ENDOF
      started OF E-STATE throw ENDOF
      landed OF c ACCOUNT-OWED ENDOF
   ;MATCH {: owed:n :}
   c RELEASE-OPEN
   owed 0<> if owed throw then ;

\ The content of the chat AWAIT last ended, read on an idle call and borrowed
\ until the next CHAT, START, COUNT-INPUT, COMPACT, EMBED, START-EMBED, REPLAY or
\ CLOSE.
: CONTENT$ ( ^call -- str )
   {: c :}
   c REQUIRE-OPEN
   c MODEL-CALL:STATE @ MATCH call-state
      idle OF ENDOF
      prepared OF E-STATE throw ENDOF
      started OF E-STATE throw ENDOF
      landed OF E-STATE throw ENDOF
   ;MATCH
   c MODEL-CALL:RESULT @ MATCH call-result
      none OF E-STATE throw ENDOF
      content OF ENDOF
      vectors OF E-STATE throw ENDOF
   ;MATCH
   c CONTENT-BUF HELD c MODEL-CALL:CONTENT-U @ SPAN:TAKE SPAN:$ ;

private

\ The output array of the chat reply last awaited or replayed.
: REPLY-OUTPUT ( ^call -- JSON:value )
   {: c :}
   c CONTENT$ drop
   c RESPONSE$ JSON:PARSE {: v :}
   v JSON:OBJECT? 0= if E-RESPONSE throw then
   v s" output" ARRAY-MEMBER ;

public

\ The output array of the chat reply last awaited or replayed, its own bytes,
\ read and borrowed as CONTENT$ is; ITEM+ takes each item for the next turn.
: OUTPUT$ ( ^call -- str ) REPLY-OUTPUT JSON:TEXT$ ;

private

: SEARCH-CALL? ( JSON:value -- bool )
   TYPE-OF s" web_search_call" JSON:STRING= ;

\ Whether seen, URLs each followed by a NUL byte, holds the URL.
: SEEN? ( str str -- bool )
   {: url:str seen:str :}
   0 begin seen 0 rot STR:SPLIT-NEXT while
      swap url STR:= if drop true exit then
   repeat 2drop false ;

\ Hands q the URL unless seen holds it, then keeps it in seen. An empty URL,
\ or one holding a NUL byte, is E-RESPONSE.
: HAND-URL ( str ^VEC:vector<u8> [ str -- ] -- )
   {: url:str seen:^ q :}
   url STR:LEN 0= if E-RESPONSE throw then
   url 0 STR:INDEX-OF MATCH option
      none OF ENDOF
      some OF drop E-RESPONSE throw ENDOF
   ;MATCH
   url seen VEC:BYTES SEEN? if exit then
   url seen VEC:APPEND
   s\" \x00" seen VEC:APPEND
   url q execute ;

\ A source of type url hands its URL; a source of another type names none.
: SOURCE ( JSON:value ^VEC:vector<u8> [ str -- ] -- )
   {: v seen:^ q :}
   v TYPE-OF s" url" JSON:STRING= 0= if exit then
   v s" url" STRING-MEMBER [: seen q HAND-URL ;] JSON:WITH-STRING ;

\ The URLs a web search call's action names: a search's sources, or the page
\ an open_page or find action read.
: ITEM-SOURCES ( JSON:value ^VEC:vector<u8> [ str -- ] -- )
   {: v seen:^ q :}
   v SEARCH-CALL? 0= if exit then
   v s" /action/url" JSON:AT MATCH option
      none OF ENDOF
      some OF
         dup JSON:STRING? 0= if E-RESPONSE throw then
         [: seen q HAND-URL ;] JSON:WITH-STRING
      ENDOF
   ;MATCH
   v s" /action/sources" JSON:AT MATCH option
      none OF ENDOF
      some OF
         dup JSON:ARRAY? 0= if E-RESPONSE throw then
         [: seen q SOURCE ;] JSON:EACH
      ENDOF
   ;MATCH ;

: EACH-SOURCE ( JSON:value ^VEC:vector<u8> [ str -- ] -- )
   {: out seen:^ q :}
   out [: seen q ITEM-SOURCES ;] JSON:EACH ;

public

\ Hands q each URL the web search calls of the chat reply last awaited or
\ replayed consulted: a search's sources and the page an open_page or find
\ action read, once each, in reply order, read as CONTENT$ is. A source the
\ reply names by no URL is skipped.
: SOURCES ( ^call [ &str -- ] -- )
   {: c q :}
   c REPLY-OUTPUT {: out :}
   HEAP:ALLOCATOR 0 [type] u8 VEC:NEW {: seen:^ :}
   [: out seen q EACH-SOURCE ;] [: seen VEC:DELETE ;] finally ;

\ The count of web search calls in the chat reply last awaited or replayed,
\ read as CONTENT$ is.
: SEARCHES ( ^call -- n )
   {: c :}
   0 c REPLY-OUTPUT [: SEARCH-CALL? if 1+ then ;] JSON:EACH ;

\ Finishes the chat request built since PARTS-RESET as CHAT does before its
\ journal lookup and answers the journal input a journal's get and put receive
\ for it, valid until the next JOURNAL-INPUT$, CHAT, START, COUNT-INPUT, COMPACT
\ or CLOSE, or call below that discards a finished request, whether one is
\ finished or not. The pending purpose selects the model and effort as at CHAT,
\ so PURPOSE! comes first. A second call answers the same input. The next CHAT
\ or START sends that request, or REPLAY restores a saved reply for it. Until
\ then a call that changes the chat request (PARTS-RESET, TEXT+, CACHE-TEXT+,
\ IMAGE+, ITEM+, PURPOSE!, PURPOSE-MODEL! and the generation model, base URL,
\ system, schema, web search, tools, effort, service tier, cache key, cache
\ mode, output limit and compaction threshold setters) or EMBED or START-EMBED
\ discards it, and it is built again from PARTS-RESET. Once CHAT, START or
\ REPLAY takes it, one that faults leaves it finished and only PARTS-RESET
\ discards it:
\ PURPOSE! then JOURNAL-INPUT$, CHAT or START answer or send it again under
\ the settings then in force, the same input when none changed.
\ In the recorder's reject, which REJECTED runs, it answers the request of the
\ chat being judged, as that chat was sent or replayed, and finishes none: the
\ call stays idle as the chat left it, its content readable. It is E-STATE
\ there when the last call was no chat, or once a word above that discards a
\ finished request, or JOURNAL-INPUT$ outside reject, ran after that chat, so
\ REJECTED comes before the next request is built.
: JOURNAL-INPUT$ ( ^call -- str )
   {: c :}
   c REQUIRE-OPEN
   c LEDGER {: l :}
   l LEDGER-JUDGING @ l LEDGER-REQUEST-HELD @ 0= and if E-STATE throw then
   c MODEL-CALL:STATE @ MATCH call-state
      idle OF
         l LEDGER-JUDGING @ if c JOURNAL-HOLD else
            false l LEDGER-REQUEST-HELD !
            c PENDING-PURPOSE c PICK-CELL !
            c PREP-JOURNAL-CHAT
            construct call-state prepared c MODEL-CALL:STATE !
         then
      ENDOF
      prepared OF ENDOF
      started OF E-STATE throw ENDOF
      landed OF E-STATE throw ENDOF
   ;MATCH
   c JOURNAL-INPUT-SPAN$ ;

\ A journal hit replays the recorded reply; otherwise the streaming request,
\ and its tier resend when one is due, is read event by event until the
\ response ends. START, AWAIT and CONTENT$: a stop hook's code AWAIT throws
\ passes on, the call idle.
: CHAT ( ^call -- str )
   {: c :}
   c START
   c AWAIT
   c CONTENT$ ;

\ Counts the input tokens of the chat request built since PARTS-RESET without
\ generating: the request stays finished, so the next CHAT or START sends what
\ was counted. Recorded and journaled as a call; it consumes the pending purpose
\ and leaves no result. A prepared, started or landed call is E-STATE.
: COUNT-INPUT ( ^call -- n )
   {: c :}
   c REQUIRE-OPEN
   c MODEL-CALL:STATE @ MATCH call-state
      idle OF ENDOF
      prepared OF E-STATE throw ENDOF
      started OF E-STATE throw ENDOF
      landed OF E-STATE throw ENDOF
   ;MATCH
   construct call-result none c MODEL-CALL:RESULT !
   c CLEAR-COUNTS
   c START-LEDGER
   c REQUIRE-GOING
   c MODEL-CALL:JOURNAL-READY @ if
      c PREP-JOURNAL-COUNT
   else
      c CHECK-CHAT
      c FINISH-INPUT
   then
   construct call-kind tally c MODEL-CALL:KIND !
   c BEGIN-SEND
   c AWAIT
   c MODEL-CALL:COUNTED @ ;

\ Replaces the input of the chat request built since PARTS-RESET with the
\ provider's compacted window, kept finished for the next COUNT-INPUT, CHAT or
\ START; it needs no schema or tools and is otherwise as COUNT-INPUT.
: COMPACT ( ^call -- )
   {: c :}
   c REQUIRE-OPEN
   c MODEL-CALL:STATE @ MATCH call-state
      idle OF ENDOF
      prepared OF E-STATE throw ENDOF
      started OF E-STATE throw ENDOF
      landed OF E-STATE throw ENDOF
   ;MATCH
   construct call-result none c MODEL-CALL:RESULT !
   c CLEAR-COUNTS
   c START-LEDGER
   c REQUIRE-GOING
   c MODEL-CALL:JOURNAL-READY @ if
      c PREP-JOURNAL-COMPACT
   else
      c CHECK-INPUT
      c FINISH-INPUT
   then
   construct call-kind compaction c MODEL-CALL:KIND !
   c BEGIN-SEND
   c AWAIT ;

\ Restores, for the request JOURNAL-INPUT$ finished, a record a journal's put
\ received for a chat call, as a journal hit does: its configuration, response,
\ content and the call id its live call recorded; it answers the content as
\ CHAT does and consumes the pending purpose. A saved rejection throws E-CAPACITY
\ or E-INCOMPLETE. It sends nothing and records nothing. Without a request
\ JOURNAL-INPUT$ finished since the last CHAT, START or REPLAY it is E-STATE;
\ one that throws keeps the request as JOURNAL-INPUT$ says.
: REPLAY ( str ^call -- str )
   {: s:str c :}
   c TAKE-PREPARED 0= if E-STATE throw then
   construct call-result none c MODEL-CALL:RESULT !
   c CLEAR-COUNTS
   c START-LEDGER
   c REQUIRE-GOING
   c JOURNAL-RECORD-BYTES c RESET-BYTES
   s c JOURNAL-RECORD-BYTES VEC:APPEND
   construct call-kind chat c MODEL-CALL:KIND !
   true c LEDGER LEDGER-REQUEST-HELD !
   c BEGIN-CALL
   c RECEIPT-RESET
   c RESTORE
   c LAND
   c AWAIT
   c CONTENT$ ;

\ START-EMBED and AWAIT.
: EMBED ( ^call -- )
   {: c :}
   c START-EMBED
   c AWAIT ;

private

: INDEX-WANT$ ( -- str ) s" VECTOR@'s index of 0 or more below the input count " ;

\ Throws E-CONFIG for index idx outside a call's count inputs.
: INDEX-REJECT ( n n -- )
   {: idx:n count:n :}
   REASON:OPEN REASON:EXPECTED
   INDEX-WANT$ REASON:APPEND count FMT:INT$ REASON:APPEND
   idx FMT:INT$ s" pass the index of an input INPUT+ added" REJECT-TAIL ;

public

\ Input idx's vector: DIMS little-endian IEEE-754 binary32 values, borrowed
\ until the next CHAT, START, COUNT-INPUT, COMPACT, EMBED, START-EMBED, REPLAY or
\ CLOSE.
: VECTOR@ ( n ^call -- str )
   {: idx:n c :}
   c MODEL-CALL:RESULT @ MATCH call-result
      none OF E-STATE throw ENDOF
      content OF E-STATE throw ENDOF
      vectors OF ENDOF
   ;MATCH
   c MODEL-CALL:INPUT-COUNT @ {: count:n :}
   idx 0 < idx count >= or if idx count INDEX-REJECT then
   c VECTORS-BUF BUF:SPAN c idx VECTOR-OFF @ c idx VECTOR-LEN @ SPAN:SUB SPAN:$ ;

: GENERATION-MODEL$ ( ^call -- str ) GEN$ ;
: EMBEDDING-MODEL$ ( ^call -- str ) EMBED-MODEL$ ;
: HTTP-STATUS ( ^call -- n ) MODEL-CALL:HTTP-STATUS @ ;
: INPUT-TOKENS ( ^call -- n ) MODEL-CALL:INPUT-TOKENS @ ;
\ The last call's recorded id: its own record, or for a replayed reply the record
\ its live call recorded; 0 when none.
: CALL-ID ( ^call -- n ) LEDGER LEDGER-CALL-ID @ ;
\ The recorder's fault from the last call, 0 when recording succeeded or did
\ not run. A caller that rethrows the call's own fault reports this one too.
: RECORD-FAULT ( ^call -- n ) LEDGER LEDGER-FAULT @ ;
\ The text the recorder's fault RECORD-FAULT reports was thrown with, empty
\ for none or a plain throw; borrowed until the call's next CHAT, START,
\ COUNT-INPUT, COMPACT, EMBED, START-EMBED, REPLAY, AWAIT, REJECTED or CLOSE.
: RECORD-FAULT$ ( ^call -- str ) RECORD-TEXT-BUF BUFFER$ ;

\ Called in the call's recorder, for one that saves the reply in the
\ transaction that books it: leaves in v, whose bytes go, exactly the record
\ the journal's put would get for this send, id the call id the recorder then
\ returns. Once that recorder returns, the put does not run; one that throws
\ leaves the put to run, as one that never calls this does. False, v empty,
\ for a send that leaves no record: a failed or cut one, or a call with no
\ journal. A replay runs no recorder. The recorder's own record text stays
\ valid. A recorder a halt cut runs again and may take the same bytes again.
\ E-STATE outside the call's recorder.
: REPLY-RECORD ( n ^VEC:vector<u8> ^call -- bool )
   {: id:n v:^ c :}
   LANDING @ c CALL>N <> if E-STATE throw then
   c RECEIPT RECEIPT-STEP @ RECORDER-STEP? 0= if E-STATE throw then
   v 0 VEC:RESIZE
   c MODEL-CALL:JOURNAL-READY @ 0= if false exit then
   id v c SEND-RECORD dup c LEDGER LEDGER-TAKEN ! ;

\ The library rejected the last call's reply: mark its record. A recorder
\ fault is thrown, kept with its text for RECORD-FAULT unless one already is.
: REJECTED ( ^call -- )
   {: c :}
   c LEDGER {: l :}
   l LEDGER-READY @ 0= if exit then
   l LEDGER-CALL-ID @ 0= if exit then
   l [: REJECT-RUN ;] catch {: rc:n :} drop
   rc 0= if exit then
   l LEDGER-FAULT @ 0= if
      rc l LEDGER-FAULT !
      rc c RECORD-TEXT-BUF CAUGHT-TEXT!
   then
   rc throw ;
: CACHED-TOKENS ( ^call -- n ) MODEL-CALL:CACHED-TOKENS @ ;
\ The tokens the last call's reply wrote to the prompt cache, in total and for
\ a 30-minute and a 12-hour lifetime; each none when the reply's usage gives no
\ such count.
: CACHE-WRITE-TOKENS ( ^call -- option<n> ) TOKENS TOKENS-WRITTEN @ ;
: CACHE-WRITE-30M-TOKENS ( ^call -- option<n> ) TOKENS TOKENS-WRITTEN-30M @ ;
: CACHE-WRITE-12H-TOKENS ( ^call -- option<n> ) TOKENS TOKENS-WRITTEN-12H @ ;
: OUTPUT-TOKENS ( ^call -- n ) MODEL-CALL:OUTPUT-TOKENS @ ;
\ Reasoning tokens are counted inside OUTPUT-TOKENS, not beside them.
: REASONING-TOKENS ( ^call -- n ) MODEL-CALL:REASONING-TOKENS @ ;
\ The ms the last call's last send was held for its window, 0 when it was not.
: HELD-MS ( ^call -- n ) LEDGER LEDGER-HELD-MS @ ;
\ How many rests the last call's START began (RESEND-WAIT!).
: RESENDS ( ^call -- n ) RECEIPT RECEIPT-RESENDS @ ;
\ The ms from the start of the last call's last transfer to its reply's first
\ byte, none when no byte came.
: FIRST-BYTE-MS ( ^call -- option<n> ) FIRST-BYTE ;
\ From now on, each send that went out writes one info line as it lands,
\ once its record is written: `<note>: <purpose> <model> tier <tier>
\ <outcome> in <ms> ms, held <h> ms, first byte <f> ms, first output <u> ms,
\ <n> B sent, <i> input tokens, <c> cached tokens, <o> output tokens, <r>
\ reasoning tokens, resend <k>`. The note and purpose are left out when empty,
\ tier is the one the reply names, none for none, outcome as the record's,
\ `no first byte` stands for a reply with none, first output is the ms after
\ dispatch a chat's stream carried its first output event, `no output` for
\ none and left out for a send that does not stream, and each usage count is
\ left out when the reply gave none. Call it before the first call.
: LOG ( -- ) 1 LOGGING ! ;

;package
