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

#include "nvtop/generic_netlink.h"

#include <errno.h>
#include <linux/genetlink.h>
#include <linux/netlink.h>
#include <stdint.h>
#include <string.h>
#include <sys/socket.h>
#include <sys/time.h>
#include <unistd.h>

#define NVTOP_GENL_MESSAGE_MAX 8192

union nvtop_genl_buffer {
  struct nlmsghdr nlh;
  struct genlmsghdr genlh;
  unsigned char bytes[NVTOP_GENL_MESSAGE_MAX];
};

static bool set_rcv_timeout(int fd, int timeout_ms) {
  if (timeout_ms <= 0)
    timeout_ms = NVTOP_GENL_DEFAULT_TIMEOUT_MS;
  struct timeval timeout = {
      .tv_sec = timeout_ms / 1000,
      .tv_usec = (timeout_ms % 1000) * 1000,
  };
  return setsockopt(fd, SOL_SOCKET, SO_RCVTIMEO, &timeout, sizeof(timeout)) == 0;
}

void nvtop_genl_client_init(struct nvtop_genl_client *client, int timeout_ms) {
  memset(client, 0, sizeof(*client));
  client->fd = -1;
  client->timeout_ms = timeout_ms > 0 ? timeout_ms : NVTOP_GENL_DEFAULT_TIMEOUT_MS;
}

void nvtop_genl_close(struct nvtop_genl_client *client) {
  if (!client)
    return;
  if (client->fd >= 0)
    close(client->fd);
  client->fd = -1;
  client->family_id = 0;
  client->next_seq = 0;
}

void nvtop_genl_attrs_init(struct nvtop_genl_attrs *attrs) {
  attrs->len = 0;
  attrs->failed = false;
}

bool nvtop_genl_attrs_put_raw(struct nvtop_genl_attrs *attrs, uint16_t type, const void *data, size_t len) {
  if (!attrs || attrs->failed) {
    errno = EINVAL;
    return false;
  }
  if (len > UINT16_MAX - NLA_HDRLEN) {
    attrs->failed = true;
    errno = EMSGSIZE;
    return false;
  }
  size_t attr_len = NLA_HDRLEN + len;
  size_t aligned_len = NLA_ALIGN(attr_len);
  if (aligned_len > sizeof(attrs->data) - attrs->len) {
    attrs->failed = true;
    errno = EMSGSIZE;
    return false;
  }
  struct nlattr header = {
      .nla_len = (uint16_t)attr_len,
      .nla_type = type,
  };
  memcpy(attrs->data + attrs->len, &header, NLA_HDRLEN);
  if (len)
    memcpy(attrs->data + attrs->len + NLA_HDRLEN, data, len);
  if (aligned_len > attr_len)
    memset(attrs->data + attrs->len + attr_len, 0, aligned_len - attr_len);
  attrs->len += aligned_len;
  return true;
}

bool nvtop_genl_attrs_put_u16(struct nvtop_genl_attrs *attrs, uint16_t type, uint16_t value) {
  return nvtop_genl_attrs_put_raw(attrs, type, &value, sizeof(value));
}

bool nvtop_genl_attrs_put_u32(struct nvtop_genl_attrs *attrs, uint16_t type, uint32_t value) {
  return nvtop_genl_attrs_put_raw(attrs, type, &value, sizeof(value));
}

bool nvtop_genl_attrs_put_u64(struct nvtop_genl_attrs *attrs, uint16_t type, uint64_t value) {
  return nvtop_genl_attrs_put_raw(attrs, type, &value, sizeof(value));
}

bool nvtop_genl_attrs_put_string(struct nvtop_genl_attrs *attrs, uint16_t type, const char *value) {
  if (!value) {
    errno = EINVAL;
    return false;
  }
  return nvtop_genl_attrs_put_raw(attrs, type, value, strlen(value) + 1);
}

static bool send_request(struct nvtop_genl_client *client, uint16_t family_id, uint8_t cmd, uint8_t version,
                         uint8_t reply_cmd, uint16_t flags, const struct nvtop_genl_attrs *req_attrs,
                         nvtop_genl_msg_cb msg_cb, void *msg_ctx) {
  if (!client) {
    errno = EINVAL;
    return false;
  }
  if (client->fd < 0 || !family_id) {
    errno = ENOTCONN;
    return false;
  }
  if (req_attrs && req_attrs->failed) {
    errno = EINVAL;
    return false;
  }
  size_t attrs_len = req_attrs ? req_attrs->len : 0;
  if (attrs_len > NVTOP_GENL_ATTRS_MAX) {
    errno = EMSGSIZE;
    return false;
  }

  union nvtop_genl_buffer request;
  size_t header_len = NLMSG_HDRLEN + GENL_HDRLEN;
  if (header_len + attrs_len > sizeof(request.bytes)) {
    errno = EMSGSIZE;
    return false;
  }
  memset(request.bytes, 0, header_len);
  struct nlmsghdr *nlh = (struct nlmsghdr *)request.bytes;
  struct genlmsghdr *genlh = (struct genlmsghdr *)(request.bytes + NLMSG_HDRLEN);
  uint32_t sequence = ++client->next_seq;
  nlh->nlmsg_len = (uint32_t)(header_len + attrs_len);
  nlh->nlmsg_type = family_id;
  nlh->nlmsg_flags = NLM_F_REQUEST | flags;
  nlh->nlmsg_seq = sequence;
  nlh->nlmsg_pid = 0;
  genlh->cmd = cmd;
  genlh->version = version;
  genlh->reserved = 0;
  if (attrs_len)
    memcpy(request.bytes + header_len, req_attrs->data, attrs_len);

  struct sockaddr_nl kernel = {
      .nl_family = AF_NETLINK,
      .nl_pid = 0,
      .nl_groups = 0,
  };
  ssize_t sent;
  do {
    sent = sendto(client->fd, request.bytes, nlh->nlmsg_len, 0, (struct sockaddr *)&kernel, sizeof(kernel));
  } while (sent < 0 && errno == EINTR);
  if (sent < 0)
    return false;
  if (sent != (ssize_t)nlh->nlmsg_len) {
    errno = EIO;
    return false;
  }

  union nvtop_genl_buffer response;
  bool expect_dump = (flags & NLM_F_DUMP) != 0;
  for (;;) {
    ssize_t received;
    do {
      received = recvfrom(client->fd, response.bytes, sizeof(response.bytes), MSG_TRUNC, NULL, NULL);
    } while (received < 0 && errno == EINTR);
    if (received < 0)
      return false;
    if (received == 0) {
      errno = ECONNRESET;
      return false;
    }
    if ((size_t)received > sizeof(response.bytes)) {
      errno = EMSGSIZE;
      return false;
    }

    int remaining = (int)received;
    for (struct nlmsghdr *reply = (struct nlmsghdr *)response.bytes; NLMSG_OK(reply, remaining);
         reply = NLMSG_NEXT(reply, remaining)) {
      if (reply->nlmsg_seq != sequence)
        continue;
      if (expect_dump && (reply->nlmsg_flags & NLM_F_DUMP_INTR)) {
        errno = EINTR;
        return false;
      }
      if (reply->nlmsg_type == NLMSG_ERROR) {
        if (reply->nlmsg_len < NLMSG_LENGTH(sizeof(struct nlmsgerr))) {
          errno = EPROTO;
          return false;
        }
        const struct nlmsgerr *error = (const struct nlmsgerr *)NLMSG_DATA(reply);
        if (error->error) {
          errno = error->error < 0 ? -error->error : error->error;
          return false;
        }
        if (!expect_dump)
          return true;
        continue;
      }
      if (reply->nlmsg_type == NLMSG_DONE) {
        int done_error = 0;
        if (reply->nlmsg_len > NLMSG_HDRLEN) {
          if (reply->nlmsg_len < NLMSG_HDRLEN + sizeof(done_error)) {
            errno = EPROTO;
            return false;
          }
          memcpy(&done_error, NLMSG_DATA(reply), sizeof(done_error));
        }
        if (done_error < 0) {
          errno = -done_error;
          return false;
        }
        if (!expect_dump) {
          errno = EPROTO;
          return false;
        }
        return true;
      }

      if (reply->nlmsg_len < NLMSG_HDRLEN + GENL_HDRLEN || reply->nlmsg_type != family_id) {
        errno = EPROTO;
        return false;
      }
      const struct genlmsghdr *reply_genl = (const struct genlmsghdr *)NLMSG_DATA(reply);
      if (reply_genl->cmd != reply_cmd) {
        errno = EPROTO;
        return false;
      }
      size_t payload_len = reply->nlmsg_len - NLMSG_HDRLEN - GENL_HDRLEN;
      const unsigned char *attrs = (const unsigned char *)reply_genl + GENL_HDRLEN;
      if (msg_cb && !msg_cb(msg_ctx, attrs, payload_len)) {
        if (errno == 0)
          errno = EIO;
        return false;
      }
      if (!expect_dump)
        return true;
    }
  }
}

static bool family_reply_cb(void *ctx, const unsigned char *attrs, size_t attrs_len) {
  uint16_t *family_id = ctx;
  struct nvtop_genl_attr_iter iter;
  struct nvtop_genl_attr attr;
  nvtop_genl_attr_iter_init(&iter, attrs, attrs_len);
  while (nvtop_genl_attr_next(&iter, &attr)) {
    if (attr.type == CTRL_ATTR_FAMILY_ID && nvtop_genl_attr_get_u16(&attr, family_id))
      return true;
  }
  return true;
}

bool nvtop_genl_open(struct nvtop_genl_client *client, const char *family_name) {
  if (!client || !family_name || !family_name[0]) {
    errno = EINVAL;
    return false;
  }
  int timeout_ms = client->timeout_ms > 0 ? client->timeout_ms : NVTOP_GENL_DEFAULT_TIMEOUT_MS;
  if (client->fd >= 0)
    nvtop_genl_close(client);
  nvtop_genl_client_init(client, timeout_ms);

  int fd = socket(AF_NETLINK, SOCK_RAW | SOCK_CLOEXEC, NETLINK_GENERIC);
  if (fd < 0)
    return false;
  struct sockaddr_nl local = {
      .nl_family = AF_NETLINK,
      .nl_pid = 0,
      .nl_groups = 0,
  };
  if (bind(fd, (struct sockaddr *)&local, sizeof(local)) < 0) {
    int saved = errno;
    close(fd);
    errno = saved;
    return false;
  }
  if (!set_rcv_timeout(fd, timeout_ms)) {
    int saved = errno;
    close(fd);
    errno = saved;
    return false;
  }
  client->fd = fd;

  struct nvtop_genl_attrs attrs;
  nvtop_genl_attrs_init(&attrs);
  if (!nvtop_genl_attrs_put_string(&attrs, CTRL_ATTR_FAMILY_NAME, family_name)) {
    int saved = errno;
    nvtop_genl_close(client);
    errno = saved;
    return false;
  }
  uint16_t family_id = 0;
  if (!send_request(client, GENL_ID_CTRL, CTRL_CMD_GETFAMILY, 1, CTRL_CMD_NEWFAMILY, 0, &attrs, family_reply_cb,
                    &family_id) ||
      !family_id) {
    int saved = errno;
    nvtop_genl_close(client);
    errno = saved ? saved : ENOENT;
    return false;
  }
  client->family_id = family_id;
  return true;
}

bool nvtop_genl_request(struct nvtop_genl_client *client, uint8_t cmd, uint8_t version,
                        const struct nvtop_genl_attrs *req_attrs, nvtop_genl_msg_cb msg_cb, void *msg_ctx) {
  if (!client) {
    errno = EINVAL;
    return false;
  }
  if (!client->family_id) {
    errno = ENOTCONN;
    return false;
  }
  return send_request(client, client->family_id, cmd, version, cmd, 0, req_attrs, msg_cb, msg_ctx);
}

bool nvtop_genl_dump(struct nvtop_genl_client *client, uint8_t cmd, uint8_t version,
                     const struct nvtop_genl_attrs *req_attrs, nvtop_genl_msg_cb msg_cb, void *msg_ctx) {
  if (!client) {
    errno = EINVAL;
    return false;
  }
  if (!client->family_id) {
    errno = ENOTCONN;
    return false;
  }
  return send_request(client, client->family_id, cmd, version, cmd, NLM_F_DUMP, req_attrs, msg_cb, msg_ctx);
}

void nvtop_genl_attr_iter_init(struct nvtop_genl_attr_iter *iter, const unsigned char *attrs, size_t attrs_len) {
  iter->pos = attrs;
  iter->remaining = attrs_len;
}

bool nvtop_genl_attr_next(struct nvtop_genl_attr_iter *iter, struct nvtop_genl_attr *attr) {
  if (!iter || !attr) {
    errno = EINVAL;
    return false;
  }
  // The end of the attributes: errno is left as it was.
  if (iter->remaining == 0)
    return false;
  if (iter->remaining < (size_t)NLA_HDRLEN) {
    errno = EPROTO;
    return false;
  }
  struct nlattr header;
  memcpy(&header, iter->pos, NLA_HDRLEN);
  if (header.nla_len < NLA_HDRLEN || header.nla_len > iter->remaining) {
    errno = EPROTO;
    return false;
  }
  size_t step = NLA_ALIGN(header.nla_len);
  if (step > iter->remaining) {
    errno = EPROTO;
    return false;
  }
  attr->type = header.nla_type & NLA_TYPE_MASK;
  attr->len = header.nla_len - NLA_HDRLEN;
  attr->data = iter->pos + NLA_HDRLEN;
  iter->pos += step;
  iter->remaining -= step;
  return true;
}

bool nvtop_genl_attr_get_u16(const struct nvtop_genl_attr *attr, uint16_t *value) {
  if (!attr || !value || attr->len != sizeof(*value))
    return false;
  memcpy(value, attr->data, sizeof(*value));
  return true;
}

bool nvtop_genl_attr_get_u32(const struct nvtop_genl_attr *attr, uint32_t *value) {
  if (!attr || !value || attr->len != sizeof(*value))
    return false;
  memcpy(value, attr->data, sizeof(*value));
  return true;
}

bool nvtop_genl_attr_get_u64(const struct nvtop_genl_attr *attr, uint64_t *value) {
  if (!attr || !value || attr->len != sizeof(*value))
    return false;
  memcpy(value, attr->data, sizeof(*value));
  return true;
}

bool nvtop_genl_attr_get_uint(const struct nvtop_genl_attr *attr, uint64_t *value) {
  if (!attr || !value)
    return false;
  if (attr->len == sizeof(uint32_t)) {
    uint32_t v32;
    memcpy(&v32, attr->data, sizeof(v32));
    *value = v32;
    return true;
  }
  if (attr->len == sizeof(uint64_t)) {
    uint64_t v64;
    memcpy(&v64, attr->data, sizeof(v64));
    *value = v64;
    return true;
  }
  return false;
}

bool nvtop_genl_attr_get_sint(const struct nvtop_genl_attr *attr, int64_t *value) {
  if (!attr || !value)
    return false;
  if (attr->len == sizeof(int32_t)) {
    int32_t v32;
    memcpy(&v32, attr->data, sizeof(v32));
    *value = v32;
    return true;
  }
  if (attr->len == sizeof(int64_t)) {
    int64_t v64;
    memcpy(&v64, attr->data, sizeof(v64));
    *value = v64;
    return true;
  }
  return false;
}

bool nvtop_genl_attr_get_string(const struct nvtop_genl_attr *attr, char *value, size_t size) {
  if (!attr || !value || !size || attr->len == 0 || attr->data[attr->len - 1] != '\0')
    return false;
  size_t copy_len = attr->len <= size ? attr->len : size;
  memcpy(value, attr->data, copy_len);
  value[size - 1] = '\0';
  return true;
}
