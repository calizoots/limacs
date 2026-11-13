#!/usr/bin/env python3
"""Talk to AirPods over Apple's accessory protocol (AAP) for Emacs (my-airpods.el).

    my-airpods.py ADDRESS

Connects to the AirPods at bluetooth ADDRESS (they must already be
connected as headphones), then:

  reads commands on stdin, one per line:
    mode off | anc | transparency | adaptive
    micmode auto | right | left       which bud's mic (auto: the one in)

  prints what the AirPods report on stdout, one JSON object per line:
    {"connected": true}
    {"mode": "anc"}
    {"battery": {"left": [87, "discharging"], "right": [...], "case": [...]}}
    {"ear": ["in", "out"]}            primary bud, then the other
    {"micmode": "auto"}
    {"error": "..."}                  then it exits

The packets are from LibrePods' notes (docs/AAP Definitions.md, captured
from AirPods Pro 2): L2CAP PSM 0x1001, a handshake, a packet that unlocks
adaptive transparency, and one asking for notifications.
"""

import json
import os
import select
import socket
import sys

PSM = 0x1001

HANDSHAKE = bytes.fromhex("00 00 04 00 01 00 02 00 00 00 00 00 00 00 00 00")
FEATURES = bytes.fromhex("04 00 04 00 4d 00 ff 00 00 00 00 00 00 00")
NOTIFICATIONS = bytes.fromhex("04 00 04 00 0f 00 ff ff ff ff")

MODES = {"off": 1, "anc": 2, "transparency": 3, "adaptive": 4}
MODE_NAMES = {v: k for k, v in MODES.items()}
PARTS = {0x08: "case", 0x04: "left", 0x02: "right"}
STATUS = {0: "unknown", 1: "charging", 2: "discharging", 4: "disconnected"}
EAR = {0: "in", 1: "out", 2: "case"}


MIC_SIDES = {"auto": 0, "right": 1, "left": 2}
MIC_SIDE_NAMES = {v: k for k, v in MIC_SIDES.items()}


def control_packet(identifier, value):
    """A control command (opcode 9): IDENTIFIER set to VALUE."""
    return bytes([0x04, 0x00, 0x04, 0x00, 0x09, 0x00, identifier, value, 0x00, 0x00, 0x00])


def mode_packet(name):
    """The packet that switches the noise control to mode NAME."""
    return control_packet(0x0D, MODES[name])


def mic_side_packet(name):
    """Which bud's mic: auto (the one in your ear), right or left."""
    return control_packet(0x01, MIC_SIDES[name])


def parse(packet):
    """What PACKET says, as a dict, or None when it's nothing we show."""
    if len(packet) < 7 or packet[:4] != b"\x04\x00\x04\x00":
        return None
    opcode = packet[4]
    if opcode == 0x09 and packet[6] == 0x0D and len(packet) >= 8:
        name = MODE_NAMES.get(packet[7])
        return {"mode": name} if name else None
    if opcode == 0x09 and packet[6] == 0x01 and len(packet) >= 8:
        name = MIC_SIDE_NAMES.get(packet[7])
        return {"micmode": name} if name else None
    if opcode == 0x04:
        count = packet[6]
        battery = {}
        for i in range(count):
            at = 7 + i * 5
            if at + 4 > len(packet):
                break
            part = PARTS.get(packet[at])
            if part:
                battery[part] = [packet[at + 2], STATUS.get(packet[at + 3], "unknown")]
        return {"battery": battery} if battery else None
    if opcode == 0x06 and len(packet) >= 8:
        return {"ear": [EAR.get(packet[6], "?"), EAR.get(packet[7], "?")]}
    return None


def say(obj):
    sys.stdout.write(json.dumps(obj) + "\n")
    sys.stdout.flush()


DEBUG = False                           # --debug: every packet, raw, on stderr


def main(address):
    sock = socket.socket(socket.AF_BLUETOOTH, socket.SOCK_SEQPACKET, socket.BTPROTO_L2CAP)
    sock.settimeout(10)
    sock.connect((address, PSM))
    sock.settimeout(None)
    for packet in (HANDSHAKE, FEATURES, NOTIFICATIONS):
        sock.send(packet)
    say({"connected": True})
    stdin = sys.stdin.fileno()
    while True:
        ready, _, _ = select.select([sock, stdin], [], [])
        if sock in ready:
            packet = sock.recv(1024)
            if not packet:
                say({"error": "the AirPods went away"})
                return
            if DEBUG:
                sys.stderr.write("got " + packet.hex(" ") + "\n")
            event = parse(packet)
            if event:
                say(event)
        if stdin in ready:
            line = os.read(stdin, 1024).decode(errors="replace")
            if not line:
                return                  # Emacs closed us
            for command in line.splitlines():
                words = command.split()
                if len(words) == 2 and words[0] == "mode" and words[1] in MODES:
                    sock.send(mode_packet(words[1]))
                elif len(words) == 2 and words[0] == "micmode" and words[1] in MIC_SIDES:
                    sock.send(mic_side_packet(words[1]))


if __name__ == "__main__":
    if "--debug" in sys.argv:
        DEBUG = True
        sys.argv.remove("--debug")
    if len(sys.argv) != 2:
        sys.exit(__doc__)
    try:
        main(sys.argv[1])
    except (OSError, socket.timeout) as err:
        say({"error": str(err)})
        sys.exit(1)
