#!/bin/bash
# Run rv on the Raspberry Pi the board is plugged into (tools/pi.conf says
# which), so that the terminal goes straight to the serial port.
#
#   tools/pi.sh build             copy the host sources to the Pi (~/rv-host)
#                                 and build rv there
#   tools/pi.sh run PROG.elf [FILE@ADDRESS]... [-- ARG...]
#                                 copy a program (and files) over and run it
#                                 there (see bin/rv.ml); files are kept in
#                                 ~/rv-host/files and only copied if changed
#   tools/pi.sh load BITSTREAM    load a bitstream into the FPGA
#
# The Pi needs opam with dune, base, stdio and ppx_jane, and socat and
# openFPGALoader. RV_OPAM_SWITCH names the opam switch (default: zinc).
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
root=$(dirname "$here")
# shellcheck disable=SC1091
. "$here/pi.conf"
pi="ssh -p $PI_PORT $PI_HOST"
pi_scp="scp -q -P $PI_PORT"
remote=rv-host
switch=${RV_OPAM_SWITCH:-zinc}
# The board's UART: the Digilent USB device's second interface.
serial_device() {
  $pi 'ls /dev/serial/by-id/usb-Digilent_Digilent_USB_Device_*-if01-port0 | head -1' < /dev/null
}

case "${1:-}" in
  build)
    tar -C "$root" -cf - host/elf.ml host/protocol.ml host/ddr_init.ml bin/rv.ml \
      | $pi "rm -rf $remote && mkdir -p $remote && tar -C $remote -xf -"
    $pi "cd $remote && cat > dune-project <<'EOP'
(lang dune 3.11)
EOP
cat > host/dune <<'EOP'
(library
 (name rv32im_host)
 (libraries base stdio)
 (preprocess
  (pps ppx_jane)))
EOP
cat > bin/dune <<'EOP'
(executable
 (name rv)
 (libraries rv32im_host unix base stdio)
 (preprocess
  (pps ppx_jane)))
EOP
opam exec --switch=$switch -- dune build --root . bin/rv.exe 2>&1 && ls -la _build/default/bin/rv.exe"
    ;;
  run)
    shift
    elf=${1:?usage: $0 run PROG.elf [FILE@ADDRESS]... [-- ARG...]}
    shift
    name=/tmp/rv-$$-$(basename "$elf")
    # One program at a time: another rv on the serial port would take half
    # of every reply.
    serial=$(serial_device)
    if $pi "pgrep -x rv.exe || pgrep -f 'socat - $serial'" < /dev/null > /dev/null; then
      echo "$0: rv (or its socat) is already running on the Pi: another program is on the board" >&2
      exit 3
    fi
    $pi_scp "$elf" "$PI_HOST:$name"
    # Files to load: copied to ~/rv-host/files unless already there.
    remote_files=()
    while [ $# -gt 0 ] && [ "$1" != "--" ]; do
      file=${1%@*}; address=${1##*@}; shift
      dest=$remote/files/$(basename "$file")
      sum=$(md5sum < "$file" | cut -d' ' -f1)
      if [ "$($pi "md5sum < $dest 2>/dev/null | cut -d' ' -f1" < /dev/null)" != "$sum" ]; then
        $pi "mkdir -p $remote/files" < /dev/null
        $pi_scp "$file" "$PI_HOST:$dest"
      fi
      remote_files+=("$dest@$address")
    done
    rv_args=("${remote_files[@]}")
    if [ $# -gt 0 ]; then rv_args+=("$@"); fi
    # The FTDI driver's default 16 ms latency timer delays every small read.
    $pi "tty=\$(basename \$(readlink -f $serial));
         echo 1 | sudo -n tee /sys/bus/usb-serial/devices/\$tty/latency_timer >/dev/null;
         RV_DDR_DEBUG=${RV_DDR_DEBUG:-} RV_SERIAL='socat - $serial,b2000000,raw,echo=0' $remote/_build/default/bin/rv.exe run $name ${rv_args[*]:-};
         status=\$?; rm -f $name; exit \$status"
    ;;
  load)
    bit=${2:?usage: $0 load BITSTREAM}
    $pi_scp "$bit" "$PI_HOST:/tmp/rv-top.bit"
    $pi "openFPGALoader -b nexys_a7_100 /tmp/rv-top.bit 2>&1 | tail -1"
    # Loading can make the board's USB serial device go away and come back:
    # wait for it, so that the next run doesn't race it.
    $pi 'for n in $(seq 1 20); do
           ls /dev/serial/by-id/usb-Digilent_Digilent_USB_Device_*-if01-port0 >/dev/null 2>&1 && break
           sleep 0.5
         done; sleep 2' < /dev/null
    ;;
  *)
    sed -n '2,14p' "$0"
    exit 2
    ;;
esac
