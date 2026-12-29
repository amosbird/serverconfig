CC ?= gcc
CFLAGS ?= -O2 -Wall -Wextra -Werror -fPIC
LDFLAGS ?= -shared
LDLIBS ?= -ldl

PREFIX ?= $(HOME)/.local
LIBDIR ?= $(PREFIX)/lib
TARGET := libfcitx5_popup_pos.so

.PHONY: all install clean

all: $(TARGET)

$(TARGET): fcitx5_popup_pos.c
	$(CC) $(CFLAGS) $(LDFLAGS) -o $@ $< $(LDLIBS)

install:
	@set -eu; \
	tmp="$$(mktemp -d)"; \
	trap 'rm -rf "$$tmp"' EXIT; \
	$(CC) $(CFLAGS) $(LDFLAGS) -o "$$tmp/$(TARGET)" fcitx5_popup_pos.c $(LDLIBS); \
	LD_PRELOAD="$$tmp/$(TARGET)" /usr/bin/true; \
	mkdir -p "$(LIBDIR)"; \
	install -m 0755 "$$tmp/$(TARGET)" "$(LIBDIR)/$(TARGET).new"; \
	mv -f "$(LIBDIR)/$(TARGET).new" "$(LIBDIR)/$(TARGET)"

clean:
	rm -f $(TARGET)
