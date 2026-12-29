CC ?= gcc
CFLAGS ?= -O2 -Wall -Wextra -fPIC -shared
LDFLAGS ?= -ldl
TARGET := libwechat_next_unread.so
BINARY ?= /opt/wechat/wechat
OFFSETS_H := wechat_offsets.generated.h

all: $(TARGET)

$(OFFSETS_H): resolve_offsets.py $(BINARY)
	python3 -B resolve_offsets.py $(BINARY) -o $@

$(TARGET): wechat_next_unread.c $(OFFSETS_H)
	$(CC) $(CFLAGS) -DWECHAT_OFFSETS_HEADER='"$(OFFSETS_H)"' -o $@ wechat_next_unread.c $(LDFLAGS)

repatch:
	sudo ./repatch

clean:
	rm -f $(TARGET) $(OFFSETS_H)

.PHONY: all repatch clean
