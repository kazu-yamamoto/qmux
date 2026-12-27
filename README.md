<p align="center">
  <img src="docs/images/qmux.svg" alt="qmux logo" height="160">
</p>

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

On Windows, `qmux-socket` and `qmux-tls` need `network` 4.0.1 or later, and so
GHC 9.12.5 or later in 9.12, or 9.14.2 or later.  They work under the native
I/O manager (WinIO) only, so an executable is to be linked with `-threaded`
and `-with-rtsopts=--io-manager=native`.

This is experimental and not on Hackage yet.
