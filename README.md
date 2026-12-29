# Modern Combat IV

[**COMBAT IV**](https://www.mobygames.com/game/222523/combat/) is a real-time multiplayer space-combat game from 1980,
played through a text terminal. Players command ships, read tactical reports, manage shields and repairs, and fight
other ships and four computer-controlled [Gorn](https://en.wikipedia.org/wiki/Gorn) bases. The universe advances
according to elapsed time when a command or event needs its state (it does not run a fixed-step simulation). The game
was originally written in FORTRAN IV for [CDC Cyber](https://en.wikipedia.org/wiki/CDC_Cyber) mainframes by Jim Logajan
and modified for [MECC Timesharing System](https://en.wikipedia.org/wiki/MECC) (MULTI) by Bob Peterson.

**Modern Combat IV** is a reimplementation of the game in Fortran 2023, based on the original source. The modernised
version keeps established commands, game rules, wording, spelling errors, and report columns where they can be
determined. The new version replaces CDC-specific storage and networking with a single Fortran server based on
[libevent](https://libevent.org/), and corrects numerical errors such as update-dependent motion.

## Requirements

The reimplementation has the following requirements:

* Unix-like operating system (Linux, BSD, macOS)
* Fortran 2023 compiler (GNU, LLVM, Intel)
* libevent 2.x with development headers
* pkg-config (optional)
* POSIX Make or Fortran Package Manager (FPM)
* Netcat
* OpenSSH for remote connections

## Build and Install

Build the server either with Make or FPM. If `~/.local/bin` is not on your `PATH`, start the installed server with
`$HOME/.local/bin/combat-server`.

### Make

Execute the provided Makefile to build the server and install it to `~/.local/bin`:

```sh
$ make
$ make install PREFIX="$HOME/.local"
```

The default compiler is `gfortran`, and the default `FFLAGS` use GNU Fortran options. For different compiler, override
both `FC` and `FFLAGS`:

```sh
$ make FC=flang FFLAGS="-O2"
```

By default, `LDLIBS` comes from `pkg-config --libs libevent`. If _libevent_ is in a non-standard directory or
_pkg-config_ is unavailable, supply the matching link flags explicitly, for example:

```sh
$ make LDLIBS="-L/usr/local/lib -levent"
```

### Fortran Package Manager

Build the server with GNU Fortran and install it to `~/.local/bin`:

```sh
$ fpm build --compiler gfortran --profile release
$ fpm install --compiler gfortran --profile release --prefix "$HOME/.local"
```

You can modify the FPM build options, if necessary:

```sh
$ export FPM_BUILD_DIR="build/fpm"
$ export FPM_LDFLAGS="$(pkg-config --libs-only-L libevent)"
$ export FPM_FFLAGS="-O2 -std=f2023"
```

### Optional 32-bit ABI

The default _libevent_ binding requires LP64: 8-byte pointers and two C-long `timeval` fields. Legacy 32-bit targets
require an explicit `COMBAT_EVENT_ILP32` definition and matching 32-bit compiler runtime and shared _libevent_.

If the target’s `time_t` is 64-bit while `suseconds_t` is 32-bit C `long`, also define `COMBAT_EVENT_TIMEVAL_TIME64`.
For Make, supply 32-bit compiler/linker flags through `FFLAGS` and `LDFLAGS`. For FPM, pass them through `FPM_FFLAGS` or
`--flag`.

## Command-Line Interface

The following command-line arguments are accepted:

| Option           | Description                                                           |
|------------------|-----------------------------------------------------------------------|
| `--address IPv4` | Numeric dotted-decimal listening address (default `127.0.0.1`).       |
| `--port PORT`    | Decimal port from 1 to 65535 (default `4000`).                        |
| `--seed SEED`    | Non-negative integer through 9223372036854775807 for repeatable runs. |
| `--help`         | Show usage and exit. Must be used alone.                              |
| `--version`      | Show version and exit. Must be used alone.                            |

The server returns exit status 0 after orderly shutdown, 2 for invalid CLI input, and 1 for initialisation or
listener/event-loop failure.

## Start the Server

Start the server:

```sh
$ combat-server
```

The server listens on `127.0.0.1:4000` until interrupted. It does not detach or run a background service. Startup,
connection, error and shutdown logs go to its terminal, game messages go to clients. Press `Ctrl`-`C` or send SIGTERM
for an orderly shutdown. New connections stop, players receive a shutdown notice when possible, and pending output
drains for at most two seconds.

The default loop-back listener is for local play or access through SSH. The server has no built-in authentication,
Telnet protocol or SSH service. It accepts up to 16 connections and 15 reserved ship slots.

## Connect to the Server

You can connect with Netcat on the game host or through SSH from another host.

### Local Connection with Netcat

Open a terminal and run:

```sh
$ nc 127.0.0.1 4000
```

The server presents `NAME`:

```sh
$ nc 127.0.0.1 4000
COMBAT IV+, ETC.
LIST COMBATI/UN=GMCS001 FOR INFO. STOP TO QUIT. H FOR HELP.
NAME
```

Enter a name of at most 20 characters. It assigns an available ship and then presents `CMDS` for commands. Names are
display labels, not authenticated identities. Pressing Enter at `CMDS` refreshes the status report. To leave without
self-destructing, close the Netcat connection (usually `Ctrl`-`C` in the client terminal). `STOP` at `CMDS` is a
self-destruct order, not a logout command.

### Remote Connection with OpenSSH

On the game host, start `combat-server` and an OpenSSH server bound at, for instance, `10.10.10.1`. Create a dedicated
SSH account, here named `combat`. Configure the SSH server to start Netcat for that account instead of an interactive
shell.

For example, add this block to `sshd_config` on the game host:

```text
Match User combat
    ForceCommand /usr/bin/nc 127.0.0.1 4000
    PermitTTY no
    DisableForwarding yes
```

Check the Netcat path with `which nc` on the game host and substitute its absolute path if needed. The account must have
a usable login shell because OpenSSH invokes `ForceCommand` through that shell. Validate the SSH server configuration
and reload it using the host’s service manager.

Each player connects with:

```sh
$ ssh -T combat@10.10.10.1
```

`-T` prevents terminal allocation so the game’s line-oriented stream is not altered by a remote terminal. Once SSH
authentication succeeds, Netcat runs on the game host and connects its input and output to `127.0.0.1:4000`.

The player sees the game’s `NAME` prompt and types commands in the same SSH terminal. Each SSH connection gets a
separate game session. Closing it disconnects that player. The client does not need Netcat and does not receive an
interactive shell on the game host.

## How to Play

A new ship begins stationary, facing outward, at a random distance of at least 10,000 km and less than 40,000 km from
the center. It has 35,000 energy, 25 missiles and two shields at power 25.

Distances are kilometres, speeds kilometres per second, and displayed angles degrees. Commands are compact: `A1,30`
means accelerate at 1 km/s² for 30 seconds, `R90,3` orders a 90 ° turn at 3 °/s. You may combine commands in one line,
such as `A1,30R90,3N`.

The game advances motion and resource use by elapsed time when a command or event is processed. Waiting can therefore
change position, heat, shields, repairs and enemy attacks even if nobody is typing.

All player input, including names and messages, is made uppercase, matching
[CDC NOS](https://en.wikipedia.org/wiki/NOS_(operating_system)) normal terminal mode. A command line is limited to 70
non-padding characters. Malformed lines are rejected instead of silently executing a truncated prefix. `E` pauses a
combined line to receive one message before subsequent commands continue.

### Commands

| Input at `CMDS`   | Effect                                                                                                 |
|-------------------|--------------------------------------------------------------------------------------------------------|
| `A x,y`           | Set signed acceleration (clamped to ±5 km/s²) for up to 300 whole seconds.                             |
| `B`               | Toggle report headings, initially off.                                                                 |
| `E`               | Enter a message, broadcast by default. Prefix with `/n` to address ship _n_.                           |
| `F`               | Request full available power on both shields.                                                          |
| `G x`             | Set sensor range in km.                                                                                |
| `H`               | Show the original short help.                                                                          |
| `I1,n`            | Show relative motion for ship _n_ or Gorn base 21–24.                                                  |
| `I2`              | Show range and bearing to the center.                                                                  |
| `I3,n`            | Show ship names. Omitted _n_ or 0 lists active ships.                                                  |
| `I4`              | Show the dayfile: up to 30 recent admissions and Gorn defeats, with departure updates.                 |
| `I5`              | Show a 15×15 sensor map.                                                                               |
| `I6`              | Show Gorn base bearings, ranges, damage and kills.                                                     |
| `L x`             | Fire a forward laser beam using up to _x_ energy, capped at 2,000.                                     |
| `M x,y`           | Launch at ship _x_ or Gorn base 21–24, optionally also y, subject to missiles and launcher cool-downs. |
| `N` or blank line | Refresh tactical and engineering reports.                                                              |
| `P x,y`           | Assign repair rate _x_ to shield 1, _y_ to shield 2, and the remainder of 1.5 points/s to hull damage. |
| `R x,y`           | Turn by up to ±360 ° at up to 6 °/s. An omitted or non-positive rate uses 6 °/s.                       |
| `S x,y`           | Set shield _x_ (clamped to 1–2) to power _y_ (clamped to 0–25), subject to damage.                     |
| `V x`             | Track active ship _x_ or Gorn base 21–24. `V0` clears tracking.                                        |
| `Z`               | Set both shields to zero power.                                                                        |
| `STOP`            | Self-destruct if no active ship or Gorn base is within 30,000 km. At `NAME`, disconnect.               |

Spaces shown between a command letter and arguments are optional. An omitted numeric argument is zero. At most three
weapon actions may appear in one command line. A message entered after `E` can contain up to 70 characters. Invalid or
unavailable targets may produce no report, following the orignal implementations’s behavior.

### Read the Reports

Tactical and engineering records may appear that are similar to:

```text
SP DMG P1 P2 SPEED COURSE AZMUTH  RANGE HEADING
 1  0: 25 25    5.  -53.1
 2  0: 25 25    0. -126.9   53.1    500 -126.9
ENERGY DMG1 DMG2 T1/M1/T2 T3 ACEL/TIM  DEG/TIM HEAT
 35000   0:   0:  0/25/ 0  0  0.0/  0    0/  0    0
```

The labels have the following meaning:

* `SP` identifies a ship,
* `DMG` its hull damage,
* `P1` and `P2` its shield power,
* `SPEED` its speed in kilometres per second,
* `RANGE` its distance from your ship,
* `COURSE`, `AZMUTH`, and `HEADING` are angles in degrees.

The engineering line shows energy, damage to each shield, remaining launcher and thrust/turn times, missile count,
acceleration and heat. The headings appear only when `B` enables them.

`I5` is a map of nearby contacts relative to your ship. `I6` reports the four Gorn bases. `I4` is the dayfile: a short
rolling record of arrivals, departures and destroyed Gorn bases, not a saved campaign file.

Terminal/user fields are blank or zero because the TCP server has no CDC login identity, times are local `HH:MM:SS` when
available. Output uses LF line endings, without CDC printer carriage control.

### Survive and Score

Start by entering `N` and `I2` to inspect your ship and its position. Use `I5` or `I6` to find contacts. Turn with `R`
before accelerating with `A` or firing `L`/`M`.

Watch energy, shield damage and heat. Powered shields drain energy. Thrust consumes energy and raises heat. Cooling and
repairs take elapsed time.

At heat 8,000 the engine fails. After hull damage is repaired and heat falls below 1,000, each successful command has a
10% chance to restore it. Energy reaching zero forces the ship to be abandoned on its next command.

**Missiles** need a target closer than 20,000 km and roughly 5 ° of the ship’s heading. Launching one costs a missile
and starts a 60-second cool-down for its launcher, even on a miss.

**Lasers** fire through a narrow forward cone and have an energy-dependent cool-down. Hits damage shields and hull. A
ship is destroyed at 100 hull damage. If another ship is at exactly the same position, both weapons treat it as
directly ahead because a zero-distance target has no bearing.

Defeating another ship awards one kill and energy, with a missile reload every fifth kill. Destroying a Gorn base
repairs hull and shields, awards a kill and energy, but the base returns after 1,200 seconds.

Gorn bases can also fire at ships. There is no final victory screen or fixed win condition in the game: survive, earn
kills, and manage your resources for as long as you choose.

The original service instructions in the greeting and `H` help, such as `LIST COMBATI/UN=GMCS001`, are preserved
historical text. They are not commands for the modern host.

## Licence

ISC
