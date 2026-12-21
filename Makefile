SBCL = sbcl
INSTALL_DIR = ~/.local/bin
LISP_SRCS := $(wildcard src/*.lisp)

all: build/cl-physics

build:
	mkdir -p $@

build/cl-physics: $(LISP_SRCS) build.lisp | build
	$(SBCL) --non-interactive --load "build.lisp"

install: build/cl-physics
	mkdir -p $(INSTALL_DIR)
	cp build/cl-physics $(INSTALL_DIR)

uninstall:
	rm -f $(INSTALL_DIR)/cl-physics

clean:
	rm -rf build

.PHONY: install uninstall clean all
