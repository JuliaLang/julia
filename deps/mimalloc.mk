## MIMALLOC ##
ifneq ($(USE_BINARYBUILDER_MIMALLOC), 1)
MIMALLOC_GIT_URL := https://github.com/microsoft/mimalloc.git
MIMALLOC_TAR_URL = https://api.github.com/repos/microsoft/mimalloc/tarball/$1
$(eval $(call git-external,mimalloc,MIMALLOC,,,$(SRCCACHE)))

MIMALLOC_BUILDDIR := $(BUILDDIR)/$(MIMALLOC_SRC_DIR)

# Build only the static library, and do not let it replace `malloc`
MIMALLOC_BUILD_OPTS := $(CMAKE_COMMON) -DCMAKE_BUILD_TYPE=Release
MIMALLOC_BUILD_OPTS += -DMI_BUILD_SHARED=OFF -DMI_BUILD_STATIC=ON -DMI_BUILD_OBJECT=OFF
MIMALLOC_BUILD_OPTS += -DMI_INSTALL_TOPLEVEL=ON -DMI_BUILD_TESTS=OFF -DMI_OVERRIDE=OFF
ifeq ($(LIBC),musl)
# musl cannot dlopen a library with initial-exec TLS
MIMALLOC_BUILD_OPTS += -DMI_TLS_MODEL=LOCAL_DYNAMIC
endif
# Do not build for a newer ISA than our baseline (mimalloc defaults to armv8.1-a on arm64)
MIMALLOC_BUILD_OPTS += -DMI_NO_OPT_ARCH=ON

$(MIMALLOC_BUILDDIR)/build-configured: $(SRCCACHE)/$(MIMALLOC_SRC_DIR)/source-extracted
	mkdir -p $(dir $@)
	cd $(dir $@) && $(CMAKE) $(MIMALLOC_BUILD_OPTS) $(dir $<)
	echo 1 > $@

$(MIMALLOC_BUILDDIR)/build-compiled: $(MIMALLOC_BUILDDIR)/build-configured
	$(MAKE) -C $(dir $<) $(MAKE_COMMON)
	echo 1 > $@

$(eval $(call staged-install, \
	mimalloc,$(MIMALLOC_SRC_DIR), \
	MAKE_INSTALL,,,))

clean-mimalloc:
	-rm -f $(MIMALLOC_BUILDDIR)/build-configured $(MIMALLOC_BUILDDIR)/build-compiled
	-$(MAKE) -C $(MIMALLOC_BUILDDIR) clean

get-mimalloc: $(MIMALLOC_SRC_FILE)
extract-mimalloc: $(SRCCACHE)/$(MIMALLOC_SRC_DIR)/source-extracted
configure-mimalloc: $(MIMALLOC_BUILDDIR)/build-configured
compile-mimalloc: $(MIMALLOC_BUILDDIR)/build-compiled
fastcheck-mimalloc: check-mimalloc
check-mimalloc: compile-mimalloc

else # USE_BINARYBUILDER_MIMALLOC

$(eval $(call bb-install,mimalloc,MIMALLOC,false))

endif # USE_BINARYBUILDER_MIMALLOC
