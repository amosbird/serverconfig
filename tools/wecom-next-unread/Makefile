CC ?= gcc
CFLAGS ?= -O2 -Wall -Wextra -fPIC -shared
LDFLAGS ?= -ldl
TARGET := libwecom_cursor_fix.so
BINARY ?= /opt/UniWecom/WeCom
OFFSETS_H := wecom_offsets.generated.h

all: $(TARGET)

$(OFFSETS_H): resolve_offsets.py $(BINARY)
	python3 -B resolve_offsets.py $(BINARY) -o $@

$(TARGET): wecom_cursor_fix.c $(OFFSETS_H)
	$(CC) $(CFLAGS) -DWECOM_OFFSETS_HEADER='"$(OFFSETS_H)"' -o $@ wecom_cursor_fix.c $(LDFLAGS)

repatch:
	sudo ./repatch

clean:
	rm -f $(TARGET) $(OFFSETS_H)

.PHONY: all repatch clean
