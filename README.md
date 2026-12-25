# Tornado

A BitTorrent client and download manager for Mac OS X, written in OCaml. It has a native
Cocoa application and a command line. It is developed on Mac OS X 10.6.8 on PowerPC.

- torrents and magnet links; HTTP and UDP trackers, DHT, peer exchange
- http, https and ftp downloads, over several connections when the server allows it
- files larger than 4 GB, also on 32-bit machines
- downloads continue after a pause, a quit, a crash or a restart of the computer
- speed limits, seeding up to a chosen ratio
- needs only libcurl, and [camlkit](https://github.com/dboris/camlkit) for the application

## Command line

```
tornado [options] SOURCE...
```

A source is a `.torrent` file, a magnet link, or an http, https or ftp address. To continue an
interrupted download, run the same command again, or `tornado` alone for all of them.
`tornado --help` lists the options.

## Building

```
dune build --release
dune build --release @test/unit/runtest
```

`curl-config` must be in the path. The application is built when camlkit is installed;
`bundle/make-app.sh` puts it together:

```
bundle/make-app.sh DESTDIR VERSION _build/default/src/gui/main.exe _build/default/src/cli/main.exe
```

`test/net` has scripts that test transfers against local servers and against peers that
misbehave. They need Python 3 and aria2. How it works inside is in [doc/DESIGN.md](doc/DESIGN.md).

## Not supported

Encrypted peer connections, uTP, version 2 torrents, choosing single files of a torrent, and
opening the port on the router (UPnP, NAT-PMP).

Tornado was started by [fraidev](https://github.com/fraidev/tornado). The engine was written
anew in December 2026.
