
#include "nvtop/interface_ring_buffer.h"

#include "stdio.h"
#include "stdlib.h"
#include "string.h"

void interface_alloc_ring_buffer(unsigned devices_count, unsigned per_device_data_saved, unsigned buffer_size,
                                 interface_ring_buffer *ring_buffer) {
  ring_buffer->ring_buffer[0] = calloc(1, sizeof(unsigned[devices_count][per_device_data_saved][2]));
  if (!ring_buffer->ring_buffer[0]) {
    perror("Cannot allocate memory: ");
    exit(EXIT_FAILURE);
  }
  ring_buffer->ring_buffer[1] = malloc(sizeof(unsigned[devices_count][per_device_data_saved][buffer_size]));
  if (!ring_buffer->ring_buffer[1]) {
    perror("Cannot allocate memory: ");
    exit(EXIT_FAILURE);
  }
  ring_buffer->buffer_size = buffer_size;
  ring_buffer->per_device_data_saved = per_device_data_saved;
  ring_buffer->monitored_dev_count = devices_count;
}

void interface_ring_buffer_take_history(interface_ring_buffer *ring_buffer, interface_ring_buffer *history) {
  assert(ring_buffer->per_device_data_saved == history->per_device_data_saved &&
         ring_buffer->buffer_size == history->buffer_size);
  INTERFACE_RING_BUFFER_INDICES(ring_buffer, indices);
  INTERFACE_RING_BUFFER_DATA(ring_buffer, data);
  INTERFACE_RING_BUFFER_INDICES(history, old_indices);
  INTERFACE_RING_BUFFER_DATA(history, old_data);
  unsigned kept = history->monitored_dev_count < ring_buffer->monitored_dev_count ? history->monitored_dev_count
                                                                                  : ring_buffer->monitored_dev_count;
  // Only the values stored are copied, at the same place: copying the whole
  // buffer would make all its memory resident
  for (unsigned device = 0; device < kept; ++device) {
    for (unsigned which = 0; which < history->per_device_data_saved; ++which) {
      unsigned start = old_indices[device][which][0], end = old_indices[device][which][1];
      indices[device][which][0] = start;
      indices[device][which][1] = end;
      unsigned *from = old_data[device][which], *to = data[device][which];
      if (end >= start) {
        memcpy(to + start, from + start, (end - start) * sizeof(*to));
      } else {
        memcpy(to + start, from + start, (history->buffer_size - start) * sizeof(*to));
        memcpy(to, from, end * sizeof(*to));
      }
    }
  }
  interface_free_ring_buffer(history);
}

void interface_free_ring_buffer(interface_ring_buffer *buffer) {
  free(buffer->ring_buffer[0]);
  free(buffer->ring_buffer[1]);
}

extern inline unsigned interface_ring_buffer_data_stored(const interface_ring_buffer *buff, unsigned device,
                                                         unsigned which_data);

extern inline unsigned interface_index_in_ring(const interface_ring_buffer *buff, unsigned device, unsigned which_data,
                                               unsigned index);

extern inline unsigned interface_ring_buffer_get(const interface_ring_buffer *buff, unsigned device,
                                                 unsigned which_data, unsigned index);

extern inline void interface_ring_buffer_push(interface_ring_buffer *buff, unsigned device, unsigned which_data,
                                              unsigned value);

extern inline void interface_ring_buffer_pop(interface_ring_buffer *buff, unsigned device, unsigned which_data);

extern inline void interface_ring_buffer_empty_select(interface_ring_buffer *buff, unsigned device,
                                                      unsigned which_data);

extern inline void interface_ring_buffer_empty(interface_ring_buffer *buff, unsigned device);
