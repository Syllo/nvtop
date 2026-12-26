# Snapshot format

`nvtop --snapshot` (`-s`) prints one JSON snapshot. `nvtop --loop` (`-l`) prints
one snapshot per update as a JSON text sequence
([RFC 7464](https://www.rfc-editor.org/rfc/rfc7464)): a record separator (RS,
`0x1E`), the snapshot, a newline, and another RS. `jq --seq`
reads and writes this format, and `nvtop --replay` (`-R`) shows it in the
interface.

```json
{
 "nvtop_snapshot_format_version": 1,
 "time": 86400123,
 "unix_time": 1765000000123,
 "update_interval": 1000,
 "host": "server-a",
 "devices": [
  { "device_name": "...", "gpu_util": 42, "temp": 324150, "...": "..." }
 ]
}
```

`time` and `unix_time` tell when the snapshot was written, in milliseconds.
`time` is read on a monotonic clock: it starts anywhere, and only the time
between two snapshots of one writer means something. It does not jump when the
clock of the machine is set, and `nvtop --replay` paces the updates with it.
`unix_time` is the time since 1970-01-01 UTC, which can jump.
`update_interval` is how often the writer writes a snapshot, the `-d` of
`nvtop -l`: `nvtop --replay` refreshes as often. `nvtop -s` leaves it out.

`host` is the name of the machine of the devices: `NVTOP_HOSTNAME` when set and
not empty, else the host name.

`nvtop_snapshot_format_version` changes only when a program reading the
snapshots could not notice the change on its own: a key removed or renamed, or a
value with another unit or meaning. New keys can appear without it changing.

## Export a recording to CSV

To plot GPU utilization during a workload, record one sample per second. Use
`--no-processes` if you only need device readings, without the process list.
Stop with Ctrl+C once the recording has at least one complete snapshot.

```sh
nvtop --loop --delay 10 --no-processes > gpu-run.jsonseq
```

With `jq`, write a header once and a row for each device in each snapshot:

```sh
jq --seq --null-input --raw-output '
  (["unix_time_ms", "host", "device_name", "pci", "gpu_util_percent",
    "mem_used_bytes", "power_draw_mw", "temp_mk", "gpu_clock_hz"] | @csv),
  (inputs as $snapshot | $snapshot.devices[] |
    [$snapshot.unix_time, $snapshot.host, .device_name, .pci,
     .gpu_util, .mem_used, .power_draw, .temp, .gpu_clock] | @csv)
' gpu-run.jsonseq > gpu-run.csv
```

`--seq` reads the record separators. The readings stay in their original
units; an unavailable reading is an empty cell, not zero.

## Values

Measurements are JSON numbers in the units below. They are integers, written
without a fraction or an exponent.

| Unit | Used for |
| --- | --- |
| millikelvin | temperatures (`324150` is 51 °C), whatever `-f` is |
| hertz | clocks |
| milliwatts | power |
| bytes | memory |
| bytes per second | throughputs |
| percent | utilizations and the fan speed |
| revolutions per minute | `fan_rpm` |
| milliseconds | `time`, `unix_time`, `update_interval` and the process CPU and elapsed times (`cpu_time_ms`, `elapsed_ms`) |

A key is there only when it has a value: a value the device or its driver does
not report is left out, as are the keys that do not apply to the device.
Strings are UTF-8: bytes that are not valid UTF-8 are replaced by U+FFFD.

## Devices

Each entry of `devices` is an object with the following keys.

### Identity

| Key | Value |
| --- | --- |
| `device_name` | string |
| `device_architecture` | string |
| `vendor` | string, the backend that reports the device (`"NVIDIA"`, `"AMD"`, ...) |
| `processing_unit` | `"GPU"`, `"NPU"`, `"PPU"` or `"HPU"` |
| `default_charts` | list of the metrics the device charts show by default, named as `ShownInfo` in the configuration file (`"gpuRate"`, `"hvxUtilRate"`, ...); only when the backend chooses them, otherwise nvtop's defaults apply |
| `memory_type` | string, such as `"GDDR6"` |
| `pci` | string, the PCI address (`"0000:01:00.0"`); not for devices that are not on a PCI bus |
| `integrated_graphics` | boolean: the device is part of the processor or the SoC. Without `fan_speed` or `fan_rpm`, it relies on system cooling |
| `memory_shared_with_host` | boolean: the device has no memory of its own and uses the system memory |
| `encode_decode_shared` | boolean: the device has one engine for encoding and decoding, reported as `encode_decode` instead of `encode` and `decode` |
| `mem_temp_sensor` | boolean: the device has a memory temperature sensor |
| `auxiliary_utilization` | `"encode_decode"` for the video engines, `"hvx_hmx"` for the HVX and HMX units of Qualcomm NPUs: which of the two the device reports, see [Utilization](#utilization) |
| `apple_slot` | string, the chassis slot (macOS only) |
| `mpx_die_index` | integer, which die of a multi-die MPX card (macOS only) |

### Capabilities

| Key | Value |
| --- | --- |
| `max_pcie_gen` | integer, the highest PCIe generation of the link |
| `max_pcie_link_width` | integer, the highest number of PCIe lanes |
| `n_shared_cores` | integer, the number of shader cores |
| `l2cache_size` | bytes |
| `n_exec_engines` | integer, the number of execution engines |
| `c2c_attachment` | boolean: the device is attached through NVLink-C2C instead of PCIe |
| `c2c_link_count` | integer, the number of NVLink-C2C links |
| `ecc_supported` | boolean: the device counts ECC errors |

### Clocks

| Key | Value |
| --- | --- |
| `gpu_clock`, `gpu_clock_max` | hertz, the graphics clock and its maximum |
| `mem_clock`, `mem_clock_max` | hertz, the memory clock and its maximum |
| `<name>_clock` | hertz, a clock domain specific to the vendor, such as `soc_clock` |
| `secondary_clocks` | list of the names of the vendor clock domains that the interface shows only on request; only when there are some |

### Temperatures

All in millikelvin.

| Key | Value |
| --- | --- |
| `temp` | the device temperature |
| `hotspot_temp` | the hottest point of the die |
| `mem_temp` | the memory temperature |
| `temp_slowdown_threshold` | where the device slows down to cool |
| `temp_hotspot_slowdown_threshold` | the same for `hotspot_temp` |
| `temp_shutdown_threshold` | where the device shuts down |
| `temp_mem_max_threshold` | the highest memory temperature for normal operation |

### Fan and power

| Key | Value |
| --- | --- |
| `fan_speed` | percent |
| `fan_rpm` | revolutions per minute |
| `power_draw` | milliwatts |
| `power_draw_max` | milliwatts, the power limit |
| `suspended` | boolean: the device is runtime suspended, and the readings that would wake it up are left out |
| `suspending` | boolean: the device is going into runtime suspend |

### Utilization

All in percent.

| Key | Value |
| --- | --- |
| `gpu_util` | the device. With `auxiliary_utilization` `"hvx_hmx"`, the mean of `hvx` and `hmx` |
| `gpu_util_busiest_engine` | the busiest engine; only on the devices measuring it |
| `encode`, `decode` | the video encoder and decoder; only with `auxiliary_utilization` `"encode_decode"`, and not with `encode_decode_shared` |
| `encode_busiest_engine`, `decode_busiest_engine` | the busiest encoder and decoder; only on the devices measuring them |
| `encode_decode` | the shared video engine; only with `auxiliary_utilization` `"encode_decode"` and `encode_decode_shared` |
| `encode_decode_busiest_engine` | the busiest shared video engine; only on the devices measuring it |
| `hvx`, `hmx` | the vector and matrix units of Qualcomm NPUs; only with `auxiliary_utilization` `"hvx_hmx"`, and then without the video keys |
| `mem_util` | the memory controller |
| `effective_load_rate` | `gpu_util` scaled by `power_draw` / `power_draw_max` |

### Memory

All in bytes.

| Key | Value |
| --- | --- |
| `mem_total`, `mem_used`, `mem_free` | the device memory. For devices sharing the system memory, `mem_used` is what processes allocated for the device, and `mem_total` that plus the system memory still available |
| `mem_reserved` | device memory reserved by the driver or firmware, in bytes, when reported. NVIDIA NVML v2 includes it in `mem_used`; do not add it again. On Intel Gaudi, treat it as a separate measurement: it may already be accounted for in `mem_used`. Gaudi reports it when nvtop can verify and access a control device that reports the reservation. |
| `mem_reserved_regions` | AMDGPU firmware's reservation table, when available: an array of objects with a numeric `id`, a `name`, and a `size` in bytes. Entries can describe address ranges rather than separate allocations. Do not sum them or add them to `mem_used`. |
| `system_total_memory`, `system_free_memory` | the system memory, for the devices sharing it |

### PCIe

| Key | Value |
| --- | --- |
| `pcie_link_gen` | integer, the current PCIe generation |
| `pcie_link_width` | integer, the current number of PCIe lanes |
| `pcie_rx`, `pcie_tx` | bytes per second received and sent over PCIe |
| `pcie_throughput` | bytes per second in both directions together; only for the devices that do not report them apart |

### NVLink

Only on the devices supporting NVLink.

| Key | Value |
| --- | --- |
| `nvlink_link_count` | integer, the number of active links, 0 when no bridge connects the device |
| `nvlink_version` | integer, the NVLink version (3 for NVLink 3.0) |
| `nvlink_rx`, `nvlink_tx` | bytes per second received and sent over all the links |
| `nvlink_flit_errors` | integer, the flit CRC errors over all the links since nvtop started |
| `nvlink_crc_errors` | integer, the data CRC errors over all the links since nvtop started |
| `nvlink_ecc_errors` | integer, the ECC data errors since nvtop started |

### Errors

| Key | Value |
| --- | --- |
| `ecc_corrected`, `ecc_uncorrected` | integers, the ECC error counts |

### SR-IOV

`sriov_functions` appears only on an SR-IOV physical function (PF) with virtual
functions (VFs). It lists the functions, the PF first. Each is an object:

| Key | Value |
| --- | --- |
| `function` | integer, 0 for the PF, N for VF N |
| `kind` | `"pf"` or `"vf"` |
| `pci` | string, the PCI address of the function |
| `driver` | string, the driver bound to the function |
| `gpu_util` | percent |
| `encode` and `decode`, or `encode_decode` with `encode_decode_shared` | percent |
| `mem_total`, `mem_used` | bytes |

### Processes

`processes` lists the processes using the device. It is missing with
`--no-processes` (`-P`), and the `-t`, `--user` and `-U` filters apply to it.
Each process is an object:

| Key | Value |
| --- | --- |
| `pid` | integer |
| `sriov_function` | integer, the `function` of `sriov_functions` the process runs on; only on a PF with VFs |
| `cmdline` | string, the command line |
| `kind` | the work of the process, `"graphic"`, `"compute"` and `"video"` (encoding or decoding), several joined by `" & "` in this order (e.g. `"graphic & video"`); or `"idle"`; absent when the type is unknown |
| `user` | string, the user name |
| `gpu_usage` | percent of the device |
| `gpu_mem_bytes_alloc` | bytes of device memory |
| `gpu_mem_usage` | percent of the device memory |
| `cpu_usage` | percent of one CPU core, above 100 for a process using several |
| `cpu_time_ms` | milliseconds of CPU time consumed by the process |
| `host_mem_bytes` | bytes of resident system memory |
| `elapsed_ms` | milliseconds since the process started, when the snapshot was taken |
| `encode` and `decode`, or `encode_decode` with `encode_decode_shared` | percent |
