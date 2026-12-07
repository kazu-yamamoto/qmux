# QMux

A Haskell implementation of [QMux](https://datatracker.ietf.org/doc/draft-ietf-quic-qmux/)
(draft-ietf-quic-qmux-02): QUIC streams over reliable byte streams such as
TCP and TLS.

| Package       | Contents                                                              |
|---------------|-----------------------------------------------------------------------|
| `qmux`        | The stream layer shared with [quic](https://github.com/kazu-yamamoto/quic), the QMux record layer and `runSession` |
| `qmux-socket` | QMux over TCP, UNIX domain sockets and socket pairs                   |
| `qmux-tls`    | QMux over TLS 1.3, with session resumption and 0-RTT                  |
| `qmux-pipe`   | QMux over pipes (POSIX only)                                          |

The API is the same as quic's: `stream`, `acceptStream`, `sendStream`,
`recvStream` and so on work on any session, QUIC or QMux, through the
`HasSession` class.

This is experimental and not on Hackage yet.  It depends on releases of
`time-manager`, `network` and `tls` still to come, pinned in `cabal.project`.
