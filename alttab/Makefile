CC ?= gcc
CFLAGS ?= -O2 -Wall -Wextra -Werror -std=gnu11
PKGS := x11 xcomposite xrender xrandr xfixes cairo pangocairo
PKG_CFLAGS := $(shell pkg-config --cflags $(PKGS))
PKG_LIBS := $(shell pkg-config --libs $(PKGS)) -lm

TARGET := win11-alttab
SRC := win11-alttab.c
PREFIX ?= $(HOME)/.local
BINDIR := $(PREFIX)/bin

.PHONY: all install clean

all: $(TARGET)

$(TARGET): $(SRC)
	$(CC) $(CFLAGS) $(PKG_CFLAGS) -o $@ $< $(PKG_LIBS)

install: $(TARGET)
	install -Dm755 $(TARGET) $(BINDIR)/$(TARGET)

clean:
	rm -f $(TARGET)
