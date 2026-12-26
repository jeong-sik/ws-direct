# Changelog

## 0.3.0 (2026-12-26)

### Added

- `Connection.read_event` reads one event. A driver can stop after each message
  and so bound what waits for the application.
- `Frame.header` is the beginning of an unmasked frame, for a server that sends
  the payload from a string without copying it into a frame.

### Changed

- `Frame.parse` answers a payload longer than `max_payload` with the new
  `Too_large`, not with `Protocol_error`. `Connection` closes with 1009
  (message too big) then. Before, the peer was told 1002, a protocol error.

### Fixed

- A fragmented message is kept in one buffer. Before, every fragment stayed
  allocated until the last one: 3,000,000 empty fragments took 180 MB and never
  reached `max_message`.
- A first fragment longer than `max_message` is refused at once.
- `Close_code.of_wire` accepts 1012 (service restart), 1013 (try again later) and
  1014 (bad gateway), which IANA has registered since the RFC. Before, a peer that
  closed with one of them got 1002, a protocol error.

## 0.2.0 (2026-09-24)

### Added

- `Endpoint.Wsd.send_text_bigstring` sends a text frame from a bigstring
  without copying it into a string first (#4).

### Fixed

- The Eio writer loop stops on a dead transport instead of spinning (#3).
- The Eio opening handshake is bounded by a wall-clock deadline (#2).
- Inbound parsing stops at the first terminal event, Fail or Close (#1).

## 0.1.0

- RFC 6455 frame codec and connection state machine (`ws-direct-core`), an
  Eio client/server driver (`ws-direct-eio`) and a gluten server adapter
  (`ws-direct-gluten`).
