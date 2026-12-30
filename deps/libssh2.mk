## libssh2
ifneq ($(USE_BINARYBUILDER_LIBSSH2), 1)
LIBSSH2_GIT_URL := https://github.com/libssh2/libssh2.git
LIBSSH2_TAR_URL = https://api.github.com/repos/libssh2/libssh2/tarball/$1
$(eval $(call git-external,libssh2,LIBSSH2,CMakeLists.txt,,$(SRCCACHE)))

ifeq ($(USE_SYSTEM_OPENSSL), 0)
$(BUILDDIR)/$(LIBSSH2_SRC_DIR)/build-configured: | $(build_prefix)/manifest/openssl
endif

LIBSSH2_OPTS := $(CMAKE_COMMON) -DBUILD_SHARED_LIBS=ON -DBUILD_EXAMPLES=OFF \
		-DCMAKE_BUILD_TYPE=Release

ifneq ($(fPIC),)
LIBSSH2_OPTS += -DCMAKE_C_FLAGS="-fPIC"
endif

ifeq ($(OS),WINNT)
LIBSSH2_OPTS += -DCRYPTO_BACKEND=WinCNG -DENABLE_ZLIB_COMPRESSION=OFF
else
LIBSSH2_OPTS += -DCRYPTO_BACKEND=OpenSSL -DENABLE_ZLIB_COMPRESSION=OFF
LIBSSH2_OPTS += -DOPENSSL_ROOT_DIR=$(build_prefix)
endif

# libssh2 links zlib whenever CMake finds it, even with compression off. Match
# LibSSH2_jll, whose Linux binaries don't (its macOS/FreeBSD ones link libz).
ifeq ($(OS),Linux)
LIBSSH2_OPTS += -DCMAKE_DISABLE_FIND_PACKAGE_ZLIB=ON
endif

ifneq (,$(findstring $(OS),Linux FreeBSD OpenBSD))
LIBSSH2_OPTS += -DCMAKE_INSTALL_RPATH="\$$ORIGIN"
endif

ifeq ($(LIBSSH2_ENABLE_TESTS), 0)
LIBSSH2_OPTS += -DBUILD_TESTING=OFF
endif

LIBSSH2_SRC_PATH := $(SRCCACHE)/$(LIBSSH2_SRC_DIR)

# Applied in this order, the same patches as in LibSSH2_jll
LIBSSH2_PATCHES := \
	libssh2-CVE-2026-7598-256d04b60d80bf1190e96b0ad1e91b2174d744b1.patch \
	libssh2-CVE-2025-15661.patch \
	libssh2-CVE-2026-55199.patch \
	libssh2-CVE-2026-55200.patch \
	libssh2-CVE-2026-58050-3449752.patch \
	libssh2-CVE-2026-58051-a9758da.patch \
	libssh2-unconst-backport.patch \
	libssh2-CVE-2026-66032.patch \
	libssh2-CVE-2026-66033.patch \
	libssh2-CVE-2026-66034.patch \
	libssh2-CVE-2026-66035.patch \
	libssh2-upstream-01-kex-null-exchange-keys-22bba2ef.patch \
	libssh2-upstream-02-extended-data-use-after-free-bf7fa4c1.patch \
	libssh2-upstream-03-zero-packet-size-b5c37a91.patch \
	libssh2-upstream-04-sftp-unexpected-eof-9438f90a.patch \
	libssh2-upstream-05-crypt-error-code-2877fa64.patch \
	libssh2-upstream-06-chacha20-short-packet-15257c08.patch \
	libssh2-upstream-07-etm-padding-18c3a345.patch \
	libssh2-upstream-08-etm-packet-length-70864b47.patch \
	libssh2-upstream-09-sftp-symlink-status-4ed26f57.patch \
	libssh2-upstream-10-server-sig-algs-overflow-b671ac9b.patch \
	libssh2-upstream-11-rekey-method-change-5a3462b1.patch \
	libssh2-upstream-12-base64-decode-overflow-8cad398b.patch \
	libssh2-upstream-13-stale-key-method-3209951d.patch \
	libssh2-upstream-14-sftp-mkdir-double-free-b9254798.patch \
	libssh2-upstream-15-agent-disconnect-loop-d0a0210b.patch \
	libssh2-upstream-16-openssh-key-double-free-2fb5803c.patch \
	libssh2-yggdrasil-rekey-block-size.patch

LIBSSH2_PATCH_PREV := $(LIBSSH2_SRC_PATH)/source-extracted
define LIBSSH2_PATCH
$$(LIBSSH2_SRC_PATH)/$1-applied: $$(LIBSSH2_PATCH_PREV)
	cd $$(LIBSSH2_SRC_PATH) && patch -p1 -f < $$(SRCDIR)/patches/$1
	echo 1 > $$@
LIBSSH2_PATCH_PREV := $$(LIBSSH2_SRC_PATH)/$1-applied
endef
$(foreach p,$(LIBSSH2_PATCHES),$(eval $(call LIBSSH2_PATCH,$p)))

$(LIBSSH2_SRC_PATH)/source-patched: $(LIBSSH2_PATCH_PREV)
	echo 1 > $@

$(BUILDDIR)/$(LIBSSH2_SRC_DIR)/build-configured: $(LIBSSH2_SRC_PATH)/source-patched
	mkdir -p $(dir $@)
	cd $(dir $@) && \
	$(CMAKE) -G"Unix Makefiles" $(dir $<) $(LIBSSH2_OPTS)
	echo 1 > $@

$(BUILDDIR)/$(LIBSSH2_SRC_DIR)/build-compiled: $(BUILDDIR)/$(LIBSSH2_SRC_DIR)/build-configured
	$(MAKE) -C $(dir $<)
	echo 1 > $@

$(BUILDDIR)/$(LIBSSH2_SRC_DIR)/build-checked: $(BUILDDIR)/$(LIBSSH2_SRC_DIR)/build-compiled
ifeq ($(OS),$(BUILD_OS))
	$(MAKE) -C $(dir $@) test
endif
	echo 1 > $@

$(eval $(call staged-install, \
	libssh2,$(LIBSSH2_SRC_DIR), \
	MAKE_INSTALL,,, \
	$$(INSTALL_NAME_CMD)libssh2.$$(SHLIB_EXT) $$(build_shlibdir)/libssh2.$$(SHLIB_EXT)))

clean-libssh2:
	-rm -f $(BUILDDIR)/$(LIBSSH2_SRC_DIR)/build-configured $(BUILDDIR)/$(LIBSSH2_SRC_DIR)/build-compiled
	-if [ -d $(BUILDDIR)/$(LIBSSH2_SRC_DIR) ]; then $(MAKE) -C $(BUILDDIR)/$(LIBSSH2_SRC_DIR) clean; fi


get-libssh2: $(LIBSSH2_SRC_FILE)
extract-libssh2: $(SRCCACHE)/$(LIBSSH2_SRC_DIR)/source-extracted
configure-libssh2: $(BUILDDIR)/$(LIBSSH2_SRC_DIR)/build-configured
compile-libssh2: $(BUILDDIR)/$(LIBSSH2_SRC_DIR)/build-compiled
fastcheck-libssh2: check-libssh2
check-libssh2: $(BUILDDIR)/$(LIBSSH2_SRC_DIR)/build-checked

else # USE_BINARYBUILDER_LIBSSH2

$(eval $(call bb-install,libssh2,LIBSSH2,false))

endif
