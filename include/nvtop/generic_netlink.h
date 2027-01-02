/*
 * Copyright (C) 2026 NVTOP contributors
 *
 * This file is part of Nvtop.
 *
 * Nvtop is free software: you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation, either version 3 of the License, or
 * (at your option) any later version.
 *
 * Nvtop is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with nvtop. If not, see <http://www.gnu.org/licenses/>.
 */

#ifndef NVTOP_GENERIC_NETLINK_H__
#define NVTOP_GENERIC_NETLINK_H__

#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>

#define NVTOP_GENL_DEFAULT_TIMEOUT_MS 2000
#define NVTOP_GENL_ATTRS_MAX 512

// A Generic Netlink client bound to one kernel family. The transport is Linux
// Generic Netlink (AF_NETLINK/NETLINK_GENERIC); callers supply their own
// command IDs and attribute formats.
struct nvtop_genl_client {
  int fd;
  uint16_t family_id;
  uint32_t next_seq;
  int timeout_ms;
};

// Netlink attributes to append to a request. The storage is sized for the
// small control messages nvtop sends; failed appends are recorded in failed.
struct nvtop_genl_attrs {
  unsigned char data[NVTOP_GENL_ATTRS_MAX];
  size_t len;
  bool failed;
};

struct nvtop_genl_attr {
  uint16_t type;
  uint16_t len;
  const unsigned char *data;
};

struct nvtop_genl_attr_iter {
  const unsigned char *pos;
  size_t remaining;
};

// Called once for each Generic Netlink message received. attrs/attrs_len are
// the message payload after the genlmsghdr. Return false to abort the request.
typedef bool (*nvtop_genl_msg_cb)(void *ctx, const unsigned char *attrs, size_t attrs_len);

void nvtop_genl_client_init(struct nvtop_genl_client *client, int timeout_ms);
bool nvtop_genl_open(struct nvtop_genl_client *client, const char *family_name);
void nvtop_genl_close(struct nvtop_genl_client *client);

void nvtop_genl_attrs_init(struct nvtop_genl_attrs *attrs);
bool nvtop_genl_attrs_put_u16(struct nvtop_genl_attrs *attrs, uint16_t type, uint16_t value);
bool nvtop_genl_attrs_put_u32(struct nvtop_genl_attrs *attrs, uint16_t type, uint32_t value);
bool nvtop_genl_attrs_put_u64(struct nvtop_genl_attrs *attrs, uint16_t type, uint64_t value);
bool nvtop_genl_attrs_put_string(struct nvtop_genl_attrs *attrs, uint16_t type, const char *value);
bool nvtop_genl_attrs_put_raw(struct nvtop_genl_attrs *attrs, uint16_t type, const void *data, size_t len);

bool nvtop_genl_request(struct nvtop_genl_client *client, uint8_t cmd, uint8_t version,
                        const struct nvtop_genl_attrs *req_attrs, nvtop_genl_msg_cb msg_cb, void *msg_ctx);
bool nvtop_genl_dump(struct nvtop_genl_client *client, uint8_t cmd, uint8_t version,
                     const struct nvtop_genl_attrs *req_attrs, nvtop_genl_msg_cb msg_cb, void *msg_ctx);

void nvtop_genl_attr_iter_init(struct nvtop_genl_attr_iter *iter, const unsigned char *attrs, size_t attrs_len);
bool nvtop_genl_attr_next(struct nvtop_genl_attr_iter *iter, struct nvtop_genl_attr *attr);
bool nvtop_genl_attr_get_u16(const struct nvtop_genl_attr *attr, uint16_t *value);
bool nvtop_genl_attr_get_u32(const struct nvtop_genl_attr *attr, uint32_t *value);
bool nvtop_genl_attr_get_u64(const struct nvtop_genl_attr *attr, uint64_t *value);
bool nvtop_genl_attr_get_uint(const struct nvtop_genl_attr *attr, uint64_t *value);
bool nvtop_genl_attr_get_sint(const struct nvtop_genl_attr *attr, int64_t *value);
bool nvtop_genl_attr_get_string(const struct nvtop_genl_attr *attr, char *value, size_t size);

#endif
