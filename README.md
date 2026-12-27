# NVTOP

NVTOP stands for Neat Videocard TOP, a GPU and accelerator task monitor with an
interface similar to htop. It displays utilization, memory, temperature, power,
and running processes for multiple devices.

NVTOP supports AMD, Apple, Huawei Ascend, Intel, NVIDIA, NVIDIA Tegra (Jetson),
Qualcomm Adreno GPUs and AI accelerators, Broadcom VideoCore, Rockchip, MetaX,
Enflame, Tenstorrent, Iluvatar CoreX, T-Head PPU, Intel Gaudi, and ARM Mali
devices. Available metrics depend on your hardware, driver, and operating
system.

![NVTOP interface](screenshot/NVTOP_ex1.png)

## Table of Contents

- [Installation](#installation)
  - [Ubuntu / Debian](#ubuntu--debian)
  - [Fedora / Red Hat / CentOS](#fedora--red-hat--centos)
  - [OpenSUSE](#opensuse)
  - [Arch Linux](#arch-linux)
  - [Gentoo](#gentoo)
  - [Homebrew](#homebrew)
  - [AppImage](#appimage)
  - [Snap](#snap)
  - [Conda-forge](#conda-forge)
  - [Pixi](#pixi)
  - [Docker](#docker)
  - [WSL2](#wsl2)
- [Using NVTOP](#using-nvtop)
- [GPU and Accelerator Support](#gpu-and-accelerator-support)
- [Building from Source](#building-from-source)
- [Troubleshooting](#troubleshooting)
  - [Reporting Layout Problems](#reporting-layout-problems)
- [License](#license)

## Installation

Install NVTOP with your package manager, use an [AppImage](#appimage) or
[Snap](#snap), or [build from source](#building-from-source).

### Ubuntu / Debian

On Ubuntu 22.04, Debian 11, and newer:

```bash
sudo apt install nvtop
```

A [PPA for Ubuntu 22.04 and newer](https://launchpad.net/~quentiumyt/+archive/ubuntu/nvtop),
maintained by [Quentin Lienhardt](https://github.com/QuentiumYT), provides NVTOP
with NVIDIA, AMD, and Intel support:

```bash
sudo add-apt-repository ppa:quentiumyt/nvtop
sudo apt install nvtop
```

### Fedora / Red Hat / CentOS

On Fedora 43 and newer:

```bash
sudo dnf install nvtop
```

On Red Hat Enterprise Linux 8, 9, and 10, enable EPEL first:

```bash
sudo dnf install -y https://dl.fedoraproject.org/pub/epel/epel-release-latest-$(rpm -E %{rhel}).noarch.rpm
sudo dnf install nvtop
```

On CentOS Stream, Rocky Linux, and AlmaLinux:

```bash
sudo dnf install -y epel-release
sudo dnf install nvtop
```

### OpenSUSE

On OpenSUSE 16.0 and newer:

```bash
sudo zypper install nvtop
```

### Arch Linux

```bash
sudo pacman -S nvtop
```

### Gentoo

```bash
sudo emerge -av nvtop
```

### Homebrew

On macOS and Linux:

```bash
brew install nvtop
```

### AppImage

Download the AppImage for your architecture (`x86_64` or `aarch64`) from the
[release page](https://github.com/Syllo/nvtop/releases/latest). Make the downloaded
file executable and run it, replacing the filename below with yours:

```bash
cd "$HOME/Downloads"
chmod u+x "nvtop-<version>-<arch>.AppImage"
./"nvtop-<version>-<arch>.AppImage"
```

The AppImage requires glibc 2.28 or newer (for example, Ubuntu 20.04+, Debian 10+,
or RHEL 8+) and your GPU drivers installed on the host.

The AppImage also holds `nvtop-aggregate`: give `aggregate` as the first
argument, or call it through a link named `nvtop-aggregate`:

```bash
./"nvtop-<version>-<arch>.AppImage" aggregate --log aggregate.log 'ssh -n a nvtop -l' 'ssh -n b nvtop -l' \
  | ./"nvtop-<version>-<arch>.AppImage" -R -
```

### Snap

Install the Snap and connect the permissions for the features you need:

```bash
snap install nvtop
# Allow terminating processes from NVTOP
snap connect nvtop:process-control
# Allow reading hardware information such as fan speed and power
snap connect nvtop:hardware-observe
# Allow listing GPU processes and their GPU usage
snap connect nvtop:system-observe
```

Listing the processes using AMD, Intel and other GPUs driven by in-kernel
drivers requires snapd from 2026 or newer. With older versions, the devices are
still monitored but their processes are not shown.

The Snap also holds `nvtop-aggregate`, run as `nvtop.nvtop-aggregate`. Its
`ssh` sources need access to your SSH keys and configuration:

```bash
# Allow nvtop-aggregate to read ~/.ssh
snap connect nvtop:ssh-keys
nvtop.nvtop-aggregate --log aggregate.log 'ssh -n a nvtop -l' 'ssh -n b nvtop -l' | nvtop -R -
```

The Snap cannot add hosts to `~/.ssh/known_hosts`: connect to each host once
with `ssh` outside the Snap first. Its configuration file is
`~/snap/nvtop/current/.config/nvtop/aggregate.ini`.

### Conda-forge

```bash
conda install --channel conda-forge nvtop
```

The package is maintained in the [conda-forge feedstock](https://github.com/conda-forge/nvtop-feedstock).

### Pixi

```bash
pixi global install nvtop
```

### Docker

For NVIDIA GPUs, install the NVIDIA drivers and
[NVIDIA Container Toolkit](https://docs.nvidia.com/datacenter/cloud-native/container-toolkit/install-guide.html#docker),
then build and run the container:

```bash
git clone https://github.com/Syllo/nvtop.git
cd nvtop
sudo docker build --tag nvtop .
sudo docker run -it --rm --runtime=nvidia --gpus=all --pid=host nvtop
```

`--pid=host` makes host GPU processes visible to NVTOP.

### WSL2

Support in WSL2 depends on your GPU vendor. For NVIDIA, follow
[NVIDIA's CUDA on WSL2 guide](https://docs.nvidia.com/cuda/wsl-user-guide/index.html#getting-started-with-cuda-on-wsl).
Use the driver provided by Windows; installing NVIDIA Linux drivers inside
WSL2 can cause driver version mismatches.

## Using NVTOP

Start the interactive monitor with:

```bash
nvtop
```

Use these keys to control the interface:

| Key | Action |
| --- | --- |
| `F2` | Open setup to choose devices, charts, and display options |
| `F6` | Change the process sort order |
| `F9` | Send a signal to the selected process |
| `F10`, `q`, or `Esc` | Quit |

The mouse works too: click a shortcut in the bottom bar, click a process to
select it, scroll the list with the wheel, and click a column header to sort by
it (click again to reverse the order). In the sort, signal, and setup windows,
click an entry to select it and double-click it to apply it (a signal is only
sent with `Enter` or its shortcut). In setup, the wheel changes the selected
value that `+`/`-` change, such as the update interval. To select text in the
terminal, hold `Shift` while dragging, or turn **Mouse support** off in **F2 →
General** (`--no-mouse` turns it off for one run).

Each device header sits above its chart by default. Header and chart groups
stack vertically, or share a row when the terminal is too short. To restore
the layout with all headers above all charts, open **F2 → General** and disable
**Group device headers with their plots**. The layout changes when you leave
setup; the choice is saved automatically when NVTOP exits cleanly. When the
terminal is too narrow for one header per chart, the headers of neighbouring
charts stack in a column above them, in GPU order. Charts are merged only when
they cannot fit otherwise, and very small terminals keep all headers above the
charts.

If headers or plots look misplaced, use the optional simulated
[layout preview to reproduce and report the problem](#reporting-layout-problems).
It also lets you explore layouts with more GPUs than your machine has.

To show the name of the machine at the end of the shortcut bar, enable
**Show the hostname** in **F2 → General**, or set `NVTOP_HOSTNAME` to the name
to show for the run.

To hide panels, enable **Hide device headers**, **Hide plots**, or **Hide main
function bar** in **F2 → General**, or **Don't display the process list** in
**F2 → Processes**. The layout updates when you leave setup; the settings are
saved on a clean exit. Hiding plots preserves your selected metrics so they
return when you show plots again, with their history starting over. Hiding the
main function bar gives its row to the rest of the interface, but you also lose
what the bar tells you: `F4` no longer turns into **FILTER** to remind you that
a process filter is active, so the first `Esc` may clear a filter you forgot
about instead of quitting, and the machine name or the replayed recording at
the end of the bar is no longer shown. The bar is drawn over that bottom row
while setup is open or while you edit a process filter (`F4` or `/`), sort
(`F6`) or send a signal (`F9`), to show the keys you can press.
The command-line equivalents are `--no-headers`, `-p` / `--no-plot`,
`-P` / `--no-processes`, and `--no-function-bar`.

In setup, the **Devices** section chooses which GPU temperature is shown and
plotted: the hotspot (the hottest point of the die, the default) or the edge
sensor. A GPU that reports only one of them shows that one. The same section
configures the utilization bars and the memory display. The **Chart** section
selects the plotted metrics, such as utilization, temperature, power, clocks,
and PCIe RX / TX load (throughput as a percentage of the link bandwidth).
On the device line and in the charts, RX is data sent to the GPU, such as an
upload from the host, and TX is data sent by the GPU, such as results read
back by the host or another GPU.

Utilization bars are green, turn yellow from 75% and red from 90%; effective
load is shown in cyan. The yellow and red levels can be moved or disabled, and
the effective load overlay hidden, in the **Devices** section.

Charts are drawn with Unicode braille dots by default, with each metric in its
own color. The bottom axis shows elapsed time in seconds, including fractional
seconds for short time ranges. Intermediate labels are omitted when they
would overlap in a narrow plot. For the original appearance, disable
**Finer plot lines** or
**Graphical utilization bars** in setup, or use `--legacy-plot` and
`--legacy-bars` on the command line. NVTOP switches to the legacy style
automatically when the locale is not UTF-8, on the Linux console, or when it
was built without wide-character ncurses. The legacy bars are also used with
`--no-color` or on terminals with fewer than 8 colors.

Preferences changed during a run are saved automatically when the interactive
monitor or replay exits cleanly, including when a replay reaches its end. They
are stored in `$XDG_CONFIG_HOME/nvtop/interface.ini` (usually
`~/.config/nvtop/interface.ini`); use `-c` to choose another file. Changes made
in setup are kept for future runs. Command-line options, `NVTOP_HOSTNAME` and
the replay's refresh interval apply to the current run only: they do not
replace the saved settings unless you change the corresponding option in setup.
The settings of GPUs that are not present are kept, and a replay leaves those
of the local GPUs untouched. Snapshot modes (`-s` and `-l`) and the layout
preview do not save interface preferences.

The setup window (F2) is the usual way to change preferences, and nvtop keeps
the file up to date. You can also edit the configuration file by hand. Each
GPU setting comes from the first of these that sets it:

1. The GPU's own `[Device]` section, the one with its `Pdev = ...` address.
2. The `[Device]` section without a `Pdev` line: the defaults for all GPUs.
3. The defaults of nvtop.

For example:

```ini
[Device]
ShownInfo = gpuRate
ShownInfo = gpuMemRate

[Device]
Pdev = 0000:01:00.0
Monitor = false
```

Every GPU shows the GPU and memory usage charts. The GPU at `0000:01:00.0` is
not monitored, and its other settings still come from the defaults. Because
the defaults have no address, the same file works on other machines, and new
GPUs get them too. A replay (`-R`) applies the defaults to the devices it
shows, except `Monitor`: all of them stay shown.

When nvtop saves the file, it only writes the GPU settings that differ from
the defaults, so your GPUs keep following the defaults you edit. Comments and
unknown options are not kept.

In the setup window (F2), turning a chart on or off under "Displayed all GPUs"
also changes the default charts, except in a replay.

![NVTOP Setup Window](screenshot/Nvtop-config.png)

For command-line help and the full manual:

```bash
nvtop --help
man nvtop
```

For scripting, `nvtop --snapshot` (`-s`) prints a JSON snapshot and
`nvtop --loop` (`-l`) prints snapshots repeatedly, as a JSON text sequence
(RFC 7464): each snapshot is between two record separators (RS, `0x1E`), which
`jq --seq` reads. Each snapshot is an object with the format version,
`nvtop_snapshot_format_version`, the `host` name of the machine, and the list
of `devices`. The format version changes only when keys are removed or renamed, or
values change meaning; new keys can appear without it changing. Snapshots
report both GPU temperatures, as `temp` and `hotspot_temp`. Measurements are
JSON numbers in SI units (temperatures in millikelvin, clocks in hertz, power in
milliwatts, memory in bytes); [docs/snapshot-format.md](docs/snapshot-format.md)
describes every key.

`nvtop --replay` (`-R`) shows the snapshots of `-l` in the interface instead of
the local devices, from a file, a named pipe or `-` for stdin. For example, to
watch the devices of another machine:

```bash
nvtop -R <(ssh -n host nvtop -l -d 10)
```

Run `ssh` with `-n`, or it reads the keys meant for nvtop. A recording replays
at the pace it was written, and the interface refreshes as often as `-l` writes
(`-d`, 0.1 s by default). A `-d` of its own, or an interval chosen in the setup
window (F2), makes it refresh less often, never more. The processes of a
replay belong to the other machine and cannot be killed.

`nvtop-aggregate` merges the snapshots of several machines, so that one nvtop
shows all their devices, each named after its machine (`GPU @host`):

```bash
nvtop-aggregate --log aggregate.log 'ssh a nvtop -l -d 10' 'ssh b nvtop -l -d 10' | nvtop -R -
```

Each source is a command, started again when it exits, or `@path` for a file or
a named pipe: `nvtop-aggregate @a @b | nvtop -R -` shows two recordings of
`nvtop -l` together, and redirecting the output instead of piping it records
the merged stream. A machine that stops answering keeps its devices, without
readings, and the others keep updating. Use `--log`: messages written to the
terminal would draw over nvtop. The commands run without the terminal and
cannot ask for a password in it, so use SSH keys; one that would ask fails, as
the log tells. The merged view updates as often as the fastest machine: the
`-d` of their `nvtop -l` sets it.

`--save-config` keeps the sources and options in
`~/.config/nvtop/aggregate.ini` (or `$XDG_CONFIG_HOME/nvtop/aggregate.ini`),
so that the next times only `nvtop-aggregate | nvtop -R -` is needed:

```bash
nvtop-aggregate --save-config --log aggregate.log 'ssh a nvtop -l -d 10' 'ssh b nvtop -l -d 10' | nvtop -R -
nvtop-aggregate | nvtop -R -
```

`--config <file>` uses another file, e.g. one per group of machines. See
`man nvtop-aggregate` for the options and the file.

### Reading the Display

Devices without memory of their own (integrated GPUs and NPUs, and
unified-memory systems such as DGX Spark) share the system memory with the
host. For them, `MEM` shows:

- **used**: the memory processes have allocated for this device only;
- **total**: that amount plus the system memory still available for new
  allocations, capped at the total system memory.

The total therefore shrinks when the CPU or other programs use more memory.
Buffers shared between processes are counted once, so the used amount is a
lower bound. If device allocations cannot be read, NVTOP shows system memory
usage instead, labeled `RAM`. Apple's memory display differs; see
[Apple](#apple).

To always see system RAM usage for these devices, start NVTOP with
`--system-memory` (`-M`) or enable it in setup (for all devices in the
**Devices** section, or per device in the **Chart** section). This only
changes the interactive display: snapshots always report the device memory in
`mem_*` and the system memory in `system_total_memory` and
`system_free_memory`.

`SYS-FAN` indicates that an integrated device has no fan of its own and relies
on system cooling (snapshots report `integrated_graphics` without `fan_speed` or
`fan_rpm`). Versions up to 3.4.0 showed `CPU-FAN` instead. Metrics the hardware
or driver does not provide appear as `N/A`.

## GPU and Accelerator Support

Install the driver for your device before running NVTOP. Support for recent
hardware is regularly added to the Linux kernel, so use a kernel recent enough
for your device; the sections below list the minimum versions for each feature.
Older kernels and drivers simply show fewer metrics.

On Linux, NVTOP only sees the processes of the current user unless run as root,
so per-process data and device memory computed from it only cover that user.
When several processes share one device client (for example after `fork()`),
its usage is shown on one of them; the others are listed without metrics.

### AMD

AMD GPUs are supported through the `amdgpu` driver. Older GPUs using `radeon`
have limited metrics. Process monitoring with `amdgpu` requires Linux 5.14 or
newer.

The GPU usage of ROCm/HIP processes is shown on these GPUs and kernels:

| GPU family | Minimum kernel |
| --- | --- |
| CDNA: MI100 / MI200 / MI300 | Linux 5.11 / 6.2 / 6.6 |
| RDNA 3 and RDNA 4 | Linux 7.3 |
| RDNA 1 and RDNA 2 | Linux 7.4 |

On other GPUs and older kernels, ROCm/HIP processes are listed without their GPU
usage.

Depending on the GPU and the kernel, NVTOP also shows:

| Information | GPUs |
| --- | --- |
| Encode/decode usage of the whole GPU, including the processes NVTOP cannot see | RDNA 3, RDNA 4, MI300, APUs from Phoenix to Strix Halo |
| SoC, fabric and video clocks, in the GPU information bar (`-i`) | Radeon VII and later, Renoir and later APUs |
| PCIe throughput, both directions together | MI300 |
| Power of the graphics alone, rather than of the whole chip | Strix Point, Krackan, Strix Halo |
| Memory traffic of the whole chip, as RX (reads) and TX (writes) | Strix Point, Krackan, Strix Halo and later APUs |

On older AMD GPUs, PCIe throughput is disabled by default because reading it
can freeze the display for a second. Enable it with `--amdgpu-pcie-bw`.

The fan percentage follows the speed the fan spins at, when the GPU reports it,
and the fan speed in RPM is shown when no percentage is available.

NVTOP gives an idle AMD GPU time to enter runtime suspend between hardware
samples and skips hardware reads while the driver reports it asleep. Sensor
readings can lag during this pause; process accounting and memory counters
still update. A GPU kept awake anyway, by running work, a display or anything
else, is read at the normal refresh rate. Starting NVTOP can wake the GPU once
during discovery.

### Intel

Intel GPUs are supported through the `i915` and `xe` drivers. Process monitoring
requires Linux 5.19 or newer.

On discrete GPUs, VRAM usage requires `CAP_PERFMON` with `i915` (and with `xe`
on older kernels). An accurate GPU frequency also requires `CAP_PERFMON`. Grant
it with `sudo setcap cap_perfmon=ep $(which nvtop)`, or run NVTOP as root.

With `xe`, discrete Arc A and B series GPUs show their memory temperature since
Linux 6.15. On Arc B series, since Linux 7.0, the GPU and memory temperatures
turn yellow and red as they near their limits.

With `xe`, the SR-IOV virtual functions of a GPU are shown under its physical
function, including those passed to a virtual machine. The device header shows
the utilization and memory of each function, with bars, compactly or not at all
(F2, Devices); a smaller terminal shows less. The process list becomes a tree:
each device has a row with its own values and its processes below it, followed
by a row for each virtual function with its processes below it. The other GPUs
take the same tree. **Process tree** in F2 → Processes is **Auto** by default,
the tree only with virtual functions; **Always** shows it without them too. The
utilization of the virtual functions requires `CAP_PERFMON` and Linux 6.16 or
newer. Their memory use and processes are only shown for virtual functions that
the `xe` driver runs on the host. Configure virtual functions and bind their
drivers before starting NVTOP: a virtual
function bound to `xe` later shows its new driver, but its memory and processes
only after a restart, and changing the number of virtual functions while
monitoring causes NVTOP to exit. When their utilization is measured, monitoring
a GPU with virtual functions keeps its engines out of their idle power state
(RC6); deselect it in setup to allow that state. The `xe` driver itself keeps
such a GPU out of runtime suspend while virtual functions are enabled.

### Intel NPU

Intel NPUs on Meteor Lake, Arrow Lake, Lunar Lake, Panther Lake, Wildcat Lake
and Nova Lake are supported through the in-kernel `intel_vpu` driver. No extra
library is needed.

| Metric | Minimum kernel |
| --- | --- |
| NPU utilization | Linux 6.11 |
| Current and maximum frequency | Linux 6.15 |
| Per-process NPU memory | Linux 6.19 |

Utilization and frequency are device-wide: the driver does not report
per-process utilization, nor the NPU temperature. Keep the refresh interval at
one second or more (the interactive default) for accurate utilization.

Listing processes requires access to `/dev/accel/accelN`, which usually means
membership in the `render` group. Without it, or on kernels before 6.19, the
NPU metrics are still shown but the memory row shows system `RAM` usage.

### AMD NPU

Ryzen AI NPUs (Phoenix, Hawk Point, Strix, Krackan, Strix Halo and their
successors) are supported through the in-kernel `amdxdna` driver. No extra
library is needed.

The NPU only appears when `/dev/accel/accelN` can be opened (usually through
membership in the `render` group). The processes using it are listed with the
NPU memory they hold. NPU utilization, per process and for the device, requires
Linux 7.4 or newer; earlier kernels show `N/A`. On Strix, Krackan and Strix
Halo, firmware also reports the device utilization on earlier kernels, with
its busiest column, along with the NPU power and frequency. These firmware
metrics are only shown while the APU graphics device is kept awake, for example
by a display, or cannot runtime-suspend.
Temperature is not reported.

### NVIDIA

NVIDIA GPUs require the NVML library provided by the NVIDIA driver. GPUs from
the Kepler generation onward are generally supported; see the
[NVML documentation](http://docs.nvidia.com/deploy/nvml-api/nvml-api-reference.html#nvml-api-reference)
for compatibility details.

NVTOP also supports NVIDIA GPUs that use the `nouveau` driver, without NVML.
It shows the temperature, fan speed and PCIe link, and the power draw on cards
that report it.

- Memory usage needs Linux 6.8 or newer.
- Memory size and usage need access to the GPU's device file
  (`/dev/dri/renderD*`). From Linux 7.3, the memory size is shown without it.
- Clocks are shown only when NVTOP runs as root, and only on some cards.
- GPU utilization and per-process GPU usage show `N/A`: nouveau does not report
  them. Processes using the GPU are still listed.

On laptops with hybrid graphics, NVTOP lets an idle NVIDIA GPU sleep. While the
GPU is awake, memory usage and clocks update every few seconds.

Jetson TK1, TX1 and TX2 boards running nouveau show their GPU as integrated,
using system memory.

The integrated GPU of Jetson modules driven by `nvgpu` (Xavier, Orin) is
monitored without NVML; see [NVIDIA Tegra](#nvidia-tegra).

GPUs that report their memory temperature (datacenter GPUs) show it after the
memory clock, as in `MEM 1215MHz  38°C`. It turns yellow within 5°C of the
memory's maximum operating temperature and red past it, as the GPU temperature
does with its slowdown temperature.

The hotspot temperature requires a driver providing NVML 13.4 or newer; older
drivers report the usual GPU temperature only.

Unified-memory systems such as DGX Spark (GB10) and RTX Spark N1X are supported.
Their memory display follows the [shared-memory behavior](#reading-the-display)
described above; in containers, make host processes visible (for example with
`--pid=host`) for complete accounting. A GPU attached through NVLink-C2C shows
`C2C LINK <n>x` instead of the PCIe link, and no PCIe throughput.

Use `nvtop -i` for an extra info bar with clocks NVML does not report (XBAR,
SYS, NVD), or `nvtop -X` to also show static specifications (shader cores, L2
cache, engines) and secondary clocks. These clocks require the NvAPI library
(`libnvidia-api.so.1`) installed by recent drivers; without it the rest of the
interface is unaffected.

### Adreno

Qualcomm Adreno GPUs are supported through the `msm` driver. Process monitoring
requires Linux 6.0 or newer.

The GPU temperature is the hottest of the GPU thermal zones. It turns yellow and
red as it nears the point where the kernel starts throttling the GPU.

### Qualcomm AI accelerators

Supported devices are Cloud AI 80, Cloud AI 100, AI200 and AI200 virtual
functions, using the Linux `qaic` driver. Cloud AI 100 and AI200 have been
tested. Support is enabled by default; use `-DQUALCOMM_CLOUD_AI_SUPPORT=OFF` to
disable it. Building requires libsystemd or libudev.

Cards are listed even before the driver is loaded. Memory, clocks, temperature
and power need a running card and permission to open `/dev/accel/accelN`, for
example through membership of its group. Processes using the card are listed;
per-process utilization and memory are not available.

Utilization (HVX and HMX bars and plots, and the NPU meter) requires the
QMonitor SDK files, publicly obtainable from the
QMonitor container image
[`ghcr.io/qualcomm/cloud_ai_mgmt_qmonitor:1.23.2.0`](https://github.com/qualcomm/cloud-ai-containers/pkgs/container/cloud_ai_mgmt_qmonitor),
and the QMonitor service running on the host; see the
[Cloud AI SDK documentation](https://qualcomm.github.io/cloud-ai-sdk-pages/)
and [repository](https://github.com/qualcomm/cloud-ai-sdk). Other Sysmon
profiling sessions on the same card can interfere with these readings. JSON
snapshots report `hvx` and `hmx`, with their mean in `gpu_util`; snapshots can
take up to three seconds longer to collect them. Without QMonitor, everything
except utilization is still shown.

CMake finds an SDK installed in `/opt/qti-aic` automatically; use
`-DQMonitor_ROOT=/path/to/sdk` for another location, or
`-DQUALCOMM_CLOUD_AI_QMONITOR_SUPPORT=OFF` to build without QMonitor. CMake may
download Protobuf headers matching the SDK into the build directory; use
`-DQMonitor_DOWNLOAD_PROTOBUF=OFF` to prevent this, or
`-DProtobuf_INCLUDE_DIR=/path/to/include` to provide them.

### Apple

Apple support on macOS is experimental, including Apple Silicon and Intel Macs
with discrete AMD GPUs. Available metrics vary by model and macOS version.
macOS builds support only the Apple backend.

- On Apple Silicon, the memory meter shows Metal allocations against total
  shared physical memory; it does not measure overall system memory pressure.
- Power, GPU clock, temperature and fan speed on Apple Silicon come from
  undocumented macOS interfaces that may change between releases; they show as
  `N/A` when unavailable. The GPU clock may be unavailable on models NVTOP has
  not been validated on. The fan is the chassis fan shared by the SoC.
- On Intel Macs with a discrete AMD GPU, temperature, power, clocks, fan speed,
  used VRAM and per-process GPU usage are reported when the driver publishes
  them.
- PCIe devices show their bus address, link generation and width, and slot name
  (for example `Slot-1` on a Mac Pro).

### Ascend

Huawei Ascend devices are supported with the DCMI library from CANN, tested on
910B3 hardware. Support is disabled by default on Linux: when building from
source, enable it with `-DASCEND_SUPPORT=ON`. For a CANN installation outside
the standard locations, also set `-DASCEND_ROOT=/path/to/Ascend`. Enabling
Ascend turns the other backends off by default; re-enable any you need with
their CMake options. Metrics depend on what the installed driver supports.

Devices with HBM also show its temperature after the memory clock. The driver
reports no limit for it, so it is not colored.

### Iluvatar CoreX

Iluvatar CoreX GPUs require the ixML runtime (`libixml.so`) supplied with the
driver. NVTOP looks for it in `/usr/local/corex/lib`, `/usr/local/corex/lib64`,
and the standard library paths; for another location, add its directory to
`LD_LIBRARY_PATH`.

### T-Head PPU

T-Head (平头哥) PPUs require the HGML runtime (`libhgml.so`) from the PPU SDK,
tested on PPU-ZW810E. NVTOP looks for it in the standard library paths and in
`/usr/local/PPU_SDK`; for another location, add its library directory to
`LD_LIBRARY_PATH`.

NVTOP shows utilization, memory, clocks, temperature, power, PCIe link and
throughput, and the processes with their memory and utilization, as far as the
installed driver supports them.

### VideoCore

Broadcom VideoCore support has been tested on Raspberry Pi 4B. It includes
frequency, temperature, utilization, memory, and H.264 decoding metrics.
Outside Raspberry Pi OS, use `linux-rpi` 6.12.y or newer and ensure `/dev/vcio`
is available.

### Rockchip

Rockchip NPU support has been tested on Orange Pi 5 Plus. It provides frequency,
temperature, and utilization.

### NVIDIA Tegra

The integrated GPU of NVIDIA Jetson modules running Linux for Tegra (the
`nvgpu` driver) is supported without NVML or any extra library. It has been
tested on a Jetson AGX Xavier with JetPack 5 (L4T R35.7). Other Jetson modules
are expected to work but have not been tested.

| Metric | Requires |
| --- | --- |
| GPU utilization, clock and temperature | |
| Encode and decode utilization | |
| Fan speed | |
| Power | root |
| Memory clock | root |
| Processes and their GPU memory | root |

Utilization is reported for the whole GPU: Tegra does not report per-process
utilization, nor whether a process uses the GPU for graphics or compute. The
fan is the module's fan, which cools the whole SoC.

Power is the GPU's own where the module measures it separately, as on AGX
Xavier. On AGX Orin, where the GPU shares its power rail with the rest of the
SoC, it is the power of both. Modules where the GPU shares a rail with the CPU,
such as Orin NX and Orin Nano, show no power.

The GPU shares the system RAM. As root, NVTOP lists the processes holding GPU
memory and `MEM` shows their total; this memory also includes the buffers of
the camera and video engines. Otherwise `MEM` shows the system RAM usage and no
process is listed. Processes are not listed inside a container with its own
PID namespace, nor from the Snap, which cannot read the memory clock either.

Refresh intervals shorter than half a second keep the GPU from powering down
while NVTOP runs.

### MetaX

MetaX GPUs require the MXSML library supplied with the driver, tested on MXC500.
See the [MetaX documentation](https://developer.metax-tech.com/doc/index).

### Enflame

Enflame GCUs require the EFML library supplied with the driver. Support has been
tested on S60, L300, and L600 devices.

### Tenstorrent

Tenstorrent Blackhole, Wormhole, and Grayskull accelerators are supported through
the [tt-kmd driver](https://github.com/tenstorrent/tt-kmd), with temperature,
power, clock, fan, PCIe, and process information. No extra library is required.

### Intel Gaudi

Intel Gaudi HPUs require the HLML library supplied with the Habana driver
packages. Support has been tested on Gaudi2 HL-225 with driver 1.24. Goya
devices are also recognized but have not been validated on hardware.

NVTOP shows utilization, memory, clock, temperature, power, PCIe, and process
information.

- Some queries are slow, so values can lag by up to one refresh interval.
- Seeing the processes of other users requires running NVTOP as root.
- Process memory is the value published by the framework (for example PyTorch),
  as shown by `hl-smi`; it appears as `N/A` when the framework does not publish
  it.
- The power limit covers the main 54 V supply only; `hl-smi` also adds the
  auxiliary 12 V supply.

### ARM Mali

ARM Mali GPUs of the Midgard and newer architectures are supported through the
DRM client usage stats interface implementation of the
[Panfrost](https://docs.kernel.org/gpu/panfrost.html) and
[Panthor](https://docs.kernel.org/gpu/panthor.html) drivers. NVTOP can show
utilization, memory, clocks, and process information for these devices. Support
has been tested on `panfrost` running on a Pine H64 Model B SBC, based on the
Allwinner H6 platform with a multi-core ARM Mali-T720 GPU.

Both drivers need GPU profiling enabled to report GPU and process utilization,
and the kernel leaves it disabled by default for power-saving reasons. NVTOP
enables profiling when it has write permission to the GPU's `profiling` sysfs
file, and restores the previous value on normal exit. This normally requires
running NVTOP as root. If profiling is already fully enabled (`1` for Panfrost,
`3` for Panthor), NVTOP leaves it unchanged. Memory and process information can
still be shown with profiling disabled.

To enable profiling manually on the system with the GPU, run the command for its
driver:

```bash
# Panfrost
echo 1 | sudo tee /sys/bus/platform/drivers/panfrost/*.gpu/profiling
# Panthor, such as the Mali-G610 in Rockchip RK3588 systems
echo 3 | sudo tee /sys/bus/platform/drivers/panthor/*.gpu/profiling
```

For Panthor, the value `3` enables both cycle and timestamp sampling. Writing `0`
to the same file disables profiling for either driver.

## Building from Source

You need CMake 3.18 or newer, a C/C++ compiler, Git, and ncurses development
packages. Use ncurses with wide-character support for finer plot lines. AMD and
Intel GPU support also use libdrm and systemd development packages.

Install the dependencies for your distribution:

**Ubuntu / Debian**

```bash
sudo apt install cmake libncurses5-dev libncursesw5-dev gcc g++ git libdrm-dev libsystemd-dev
```

**Fedora / Red Hat / CentOS**

```bash
sudo dnf install cmake ncurses-devel gcc gcc-c++ git libdrm-devel systemd-devel
```

**OpenSUSE**

```bash
sudo zypper install cmake ncurses-devel gcc gcc-c++ git libdrm-devel
```

Some vendors also need a library supplied with their driver or SDK. Libraries
marked *runtime* are loaded when NVTOP starts, so they are not needed to build:

| Vendor | Library | CMake option |
| --- | --- | --- |
| NVIDIA | NVML (runtime), optional NvAPI | `NVIDIA_SUPPORT` |
| NVIDIA (nouveau) | libsystemd or libudev | `NOUVEAU_SUPPORT` |
| AMD, Intel | libdrm; libsystemd or libudev | `AMDGPU_SUPPORT`, `INTEL_SUPPORT` |
| Ascend | DCMI from CANN | `ASCEND_SUPPORT` (off by default) |
| MetaX | MXSML | `METAX_SUPPORT` |
| Enflame | EFML | `ENFLAME_SUPPORT` |
| Iluvatar CoreX | ixML (runtime) | `IXML_SUPPORT` |
| T-Head PPU | HGML (runtime) | `PPU_SUPPORT` |
| Intel Gaudi | HLML (runtime) | `GAUDI_SUPPORT` |
| Intel NPU, AMD NPU | none | `INTEL_NPU_SUPPORT`, `AMD_NPU_SUPPORT` |
| ARM Mali (Panfrost, Panthor) | libdrm | `PANFROST_SUPPORT`, `PANTHOR_SUPPORT` |
| Qualcomm AI accelerators | libsystemd or libudev; optional QMonitor SDK module | `QUALCOMM_CLOUD_AI_SUPPORT` |
| NVIDIA Tegra | none | `TEGRA_SUPPORT` |

Support for each vendor is enabled by default where available and can be turned
off with `-D<OPTION>=OFF`. Then build:

```bash
git clone https://github.com/Syllo/nvtop.git
cd nvtop
cmake -S . -B build -DNVIDIA_SUPPORT=ON -DAMDGPU_SUPPORT=ON -DINTEL_SUPPORT=ON
cmake --build build
sudo cmake --install build
```

For an installation without root privileges, set an installation prefix during
configuration and omit `sudo` when installing:

```bash
cmake -S . -B build -DCMAKE_INSTALL_PREFIX="$HOME/.local"
cmake --build build
cmake --install build
```

Ensure the chosen prefix's `bin` directory is in your `PATH`.

Select a build type with `-DCMAKE_BUILD_TYPE=`: `Release` (no debug info),
`RelWithDebInfo` (with debug info), or `Debug` (warnings and sanitizers, for
development).

## Troubleshooting

- **Missing or unreadable plot characters:** Try `nvtop --legacy-plot`. When
  building from source, install ncurses with wide-character support and rebuild
  in a clean build directory.
- **`ncurses: cannot initialize terminal type`:** Ensure `$TERM` matches your
  terminal and is not `unknown`. In PuTTY, set **Terminal-type string** to
  `putty` under **Connection > Data > Terminal Details**.
- **`NO GPU to monitor.` with NVIDIA:** Ensure the NVIDIA driver and its NVML
  library (`libnvidia-ml.so.1`) are installed and available. In WSL2, use the
  Windows-provided driver as described in [WSL2](#wsl2).
- **Missing processes or metrics:** Check the driver and kernel requirements
  in [GPU and Accelerator Support](#gpu-and-accelerator-support), along with
  permissions to access the device and processes.
- **Build errors inside a Conda environment:** Try `conda deactivate` before
  running CMake.

### Reporting Layout Problems

If NVTOP shows misplaced headers or plots, overlapping panels, or another
unexpected layout, reproduce it with the optional `nvtop-layout-preview`
program. It uses the same interface with simulated GPUs, so you can test any
GPU count without needing that hardware.

Follow [Building from Source](#building-from-source) to install the build
dependencies and get the source. From the source directory, enable and build
the preview; it is compiled only with `NVTOP_BUILD_LAYOUT_PREVIEW=ON`:

```sh
cmake -S . -B build -DNVTOP_BUILD_LAYOUT_PREVIEW=ON
cmake --build build --target nvtop-layout-preview -j
./build/src/nvtop-layout-preview --gpus 4 --metrics 2 --extra-rows 0
```

Match the settings to the NVTOP layout you want to report:

| Preview option | What to set |
| --- | --- |
| `--gpus N` | Number of GPUs shown, from 1 to 64 (default: 4) |
| `--metrics N` | Number of metrics plotted per GPU, from 0 (no plot) to 4 (default: 2) |
| `--metrics 1,2,3,4` | Separate metric counts for GPUs 0, 1, 2 and 3; the list repeats if there are more GPUs |
| `--extra-rows N` | Extra rows below each standard three-row header, from 0 to 3 (default: 0) |
| `--sriov-vfs N` | Make GPU 0 an SR-IOV physical function with N virtual functions, from 0 to 63 (default: 0) |
| `--sriov-vfs 4,0,8` | Separate virtual function counts for GPUs 0, 1 and 2; the GPUs after the list have none |
| `--legacy-layout` | Start with all headers above all plots |
| `--no-headers` | Hide the device headers |
| `-p`, `--no-plot` | Hide all plots while preserving the selected metrics |
| `-P`, `--no-processes` | Hide the simulated process list |
| `--no-function-bar` | Hide the main function bar |
| `--no-mouse` | Leave the mouse to the terminal |

You can combine the visibility options, just as in NVTOP. For example, show
only plots for four GPUs with two metrics each:

```sh
./build/src/nvtop-layout-preview --gpus 4 --metrics 2 --no-headers --no-processes
```

Use `--no-plot --no-processes` to show only headers, or
`--no-headers --no-plot` to show only processes. These controls are also
available in the preview's **F2** menu. Even with all three panels hidden,
you can still open setup or press **d** to capture a report.

For header rows, use `--extra-rows 0` with the standard headers and
`--extra-rows 1` for the extra dynamic info row enabled by `nvtop -i`
(`--gpu-info`). With `nvtop -X` (`--all-info`), count the total extra rows
actually shown: the dynamic info row plus the rows of static specs and
secondary clocks. Usually this means `--extra-rows 2`, but use
`--extra-rows 3` if there are three extra rows. The row count depends on the
information your GPUs report.

For example, four GPUs with two metrics each and one extra header row:

```sh
./build/src/nvtop-layout-preview --gpus 4 --metrics 2 --extra-rows 1
```

For four GPUs with one, two, three and four metrics respectively, and two
extra header rows:

```sh
./build/src/nvtop-layout-preview --gpus 4 --metrics 1,2,3,4 --extra-rows 2
```

Press **F2** to select individual metrics, adjust header info, or change the
monitored GPUs; press **t** to compare the grouped and original layouts. Preview
settings last only for this session, so match any relevant saved NVTOP
preferences manually. Press **q** to quit without a report.

To capture and report the problem:

1. Keep the terminal at the size where the problem appears and take a
   screenshot of **real NVTOP**, if possible.
2. Quit NVTOP and run the preview in the **same terminal, without resizing**,
   using matching GPU counts, plot metric counts and extra header rows.
3. Press **d** to stop the preview and print the `NVTOP_LAYOUT_REPORT` line.
   This also works while setup is open.
4. Open a [bug report](https://github.com/Syllo/nvtop/issues). Paste the
   **complete report line** into a code block and attach the NVTOP screenshot
   if available. Include the preview command, any steps needed to reproduce
   the problem, and a description of what looks wrong and what you expected.

The report records the terminal size, settings, metric counts, GPU-to-plot
assignments, and actual positions and sizes of the headers, plots, process
list and setup window. Keeping the terminal size unchanged lets us compare
those positions with your NVTOP screenshot.

## License

NVTOP is licensed under GPLv3 or any later version. See [COPYING](COPYING) for
the full license.
