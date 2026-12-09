## LMDB ##
# LMDB is statically linked into libjulia-codegen (see src/objcache.cpp), so we
# always build it from source as a static archive rather than consuming the
# shared library shipped by LMDB_jll.
LMDB_GIT_URL := https://github.com/LMDB/lmdb.git
LMDB_TAR_URL = https://api.github.com/repos/LMDB/lmdb/tarball/$1
# LMDB builds in its source tree, so each build needs its own extraction.
$(eval $(call git-external,lmdb,LMDB,,,$(BUILDDIR)))

LMDB_SRC_SUBDIR := libraries/liblmdb
LMDB_BUILD_OPTS := CC="$(CC)" AR="$(AR)" prefix=$(abspath $(build_prefix))
# -fPIC so the static archive can be linked into the libjulia-codegen shared library
LMDB_BUILD_OPTS += XCFLAGS="$(CFLAGS) $(fPIC)"
# we pass our flags to LMDB via XCFLAGS, but this only works as long as
# nothing overrides CFLAGS; so restore the default LMDB CFLAGS here
# (this is important for libjulia_jll)
LMDB_BUILD_OPTS += CFLAGS='$$(THREADS) $$(OPT) $$(W) $$(XCFLAGS)'
# Select LMDB's robust lock backend: robust pthread mutexes on Linux, flock()
# locks (patched in, see 0008) on Apple and the BSDs.
LMDB_BUILD_OPTS += CPPFLAGS="-DMDB_USE_ROBUST=1"

# The patches are applied to the extracted source, where a patch can be applied only
# once and cannot be taken out again. Extract the source again when a patch changes,
# and when this file does, which is what changes when a patch is added or removed.
# (A Git checkout of LMDB is left alone: it is not extracted, and may have local edits.)
LMDB_PATCHES := \
	0002-Refuse-to-open-environments-on-network-filesystems.patch \
	0003-Refuse-to-open-environments-across-pid-namespaces.patch \
	0006-Retry-when-commits-race-a-reader-copying-the-meta-page.patch \
	0007-Reject-pages-newer-than-the-transaction.patch \
	0008-Add-a-flock-lock-backend.patch
ifeq (,$(filter lmdb 1,$(DEPS_GIT)))
$(BUILDDIR)/$(LMDB_SRC_DIR)/source-extracted: $(SRCDIR)/lmdb.mk $(addprefix $(SRCDIR)/patches/,$(LMDB_PATCHES))
endif

$(BUILDDIR)/$(LMDB_SRC_DIR)/remote-fs.patch-applied: $(BUILDDIR)/$(LMDB_SRC_DIR)/source-extracted
	cd $(BUILDDIR)/$(LMDB_SRC_DIR) && \
		patch -p1 -f < $(SRCDIR)/patches/0002-Refuse-to-open-environments-on-network-filesystems.patch
	echo 1 > $@

$(BUILDDIR)/$(LMDB_SRC_DIR)/pidns.patch-applied: $(BUILDDIR)/$(LMDB_SRC_DIR)/remote-fs.patch-applied
	cd $(BUILDDIR)/$(LMDB_SRC_DIR) && \
		patch -p1 -f < $(SRCDIR)/patches/0003-Refuse-to-open-environments-across-pid-namespaces.patch
	echo 1 > $@

$(BUILDDIR)/$(LMDB_SRC_DIR)/reader-meta-race.patch-applied: $(BUILDDIR)/$(LMDB_SRC_DIR)/pidns.patch-applied
	cd $(BUILDDIR)/$(LMDB_SRC_DIR) && \
		patch -p1 -f < $(SRCDIR)/patches/0006-Retry-when-commits-race-a-reader-copying-the-meta-page.patch
	echo 1 > $@

$(BUILDDIR)/$(LMDB_SRC_DIR)/newer-pages.patch-applied: $(BUILDDIR)/$(LMDB_SRC_DIR)/reader-meta-race.patch-applied
	cd $(BUILDDIR)/$(LMDB_SRC_DIR) && \
		patch -p1 -f < $(SRCDIR)/patches/0007-Reject-pages-newer-than-the-transaction.patch
	echo 1 > $@

$(BUILDDIR)/$(LMDB_SRC_DIR)/flock.patch-applied: $(BUILDDIR)/$(LMDB_SRC_DIR)/newer-pages.patch-applied
	cd $(BUILDDIR)/$(LMDB_SRC_DIR) && \
		patch -p1 -f < $(SRCDIR)/patches/0008-Add-a-flock-lock-backend.patch
	echo 1 > $@

$(BUILDDIR)/$(LMDB_SRC_DIR)/source-patched: $(BUILDDIR)/$(LMDB_SRC_DIR)/flock.patch-applied
	echo 1 > $@

$(BUILDDIR)/$(LMDB_SRC_DIR)/build-configured: $(BUILDDIR)/$(LMDB_SRC_DIR)/source-patched
	echo 1 > $@

$(BUILDDIR)/$(LMDB_SRC_DIR)/build-compiled: $(BUILDDIR)/$(LMDB_SRC_DIR)/build-configured
	$(MAKE) -C $(BUILDDIR)/$(LMDB_SRC_DIR)/$(LMDB_SRC_SUBDIR) $(MAKE_COMMON) $(LMDB_BUILD_OPTS) liblmdb.a
	echo 1 > $@

define LMDB_INSTALL
	mkdir -p $2/$$(build_libdir)
	mkdir -p $2/$$(build_includedir)
	cp $1/$(LMDB_SRC_SUBDIR)/liblmdb.a $2/$$(build_libdir)/
	cp $1/$(LMDB_SRC_SUBDIR)/lmdb.h $2/$$(build_includedir)/
endef
$(eval $(call staged-install, \
	lmdb,$(LMDB_SRC_DIR), \
	LMDB_INSTALL,,,))

clean-lmdb:
	-rm -f $(BUILDDIR)/$(LMDB_SRC_DIR)/build-configured $(BUILDDIR)/$(LMDB_SRC_DIR)/build-compiled
	-if [ -d $(BUILDDIR)/$(LMDB_SRC_DIR)/$(LMDB_SRC_SUBDIR) ]; then $(MAKE) -C $(BUILDDIR)/$(LMDB_SRC_DIR)/$(LMDB_SRC_SUBDIR) $(MAKE_COMMON) clean; fi

get-lmdb: $(LMDB_SRC_FILE)
extract-lmdb: $(BUILDDIR)/$(LMDB_SRC_DIR)/source-extracted
configure-lmdb: $(BUILDDIR)/$(LMDB_SRC_DIR)/build-configured
compile-lmdb: $(BUILDDIR)/$(LMDB_SRC_DIR)/build-compiled
fastcheck-lmdb: check-lmdb
check-lmdb: compile-lmdb
