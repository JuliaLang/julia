## Zstd ##
ifneq ($(USE_BINARYBUILDER_ZSTD), 1)
ZSTD_GIT_URL := https://github.com/facebook/zstd.git
ZSTD_TAR_URL = https://api.github.com/repos/facebook/zstd/tarball/$1
$(eval $(call git-external,zstd,ZSTD,,,$(BUILDDIR)))
$(BUILDDIR)/$(ZSTD_SRC_DIR)/source-extracted: export MSYS=$(MSYS_NONEXISTENT_SYMLINK_TARGET_FIX)

ZSTD_BUILD_OPTS := CC="$(CC)" MOREFLAGS="-DZSTD_MULTITHREAD $(fPIC) $(SANITIZE_OPTS)" bindir=$(build_private_libexecdir)
ifeq ($(OS), WINNT)
# Zstd detects "Windows" not WINNT, ordinarily from the inherited $(OS), but it expects the
# override to be done using TARGET_SYSTEM.
ZSTD_BUILD_OPTS += TARGET_SYSTEM="Windows"
endif

$(BUILDDIR)/$(ZSTD_SRC_DIR)/build-configured: $(BUILDDIR)/$(ZSTD_SRC_DIR)/source-extracted
	echo 1 > $@

# link the zstd program to libzstd like the JLL does, instead of building the library into it
$(BUILDDIR)/$(ZSTD_SRC_DIR)/build-compiled: $(BUILDDIR)/$(ZSTD_SRC_DIR)/build-configured
ifeq ($(OS), WINNT)
	$(MAKE) -C $(dir $<) $(MAKE_COMMON) $(ZSTD_BUILD_OPTS)
else
	$(MAKE) -C $(dir $<) $(MAKE_COMMON) $(ZSTD_BUILD_OPTS) lib-release
	$(MAKE) -C $(dir $<)programs $(MAKE_COMMON) $(ZSTD_BUILD_OPTS) BACKTRACE=0 zstd-dll
endif
	echo 1 > $@

ZSTD_POST_INSTALL := $(INSTALL_NAME_CMD)libzstd.$(SHLIB_EXT) $(build_shlibdir)/libzstd.$(SHLIB_EXT)
ifeq ($(OS), Darwin)
ZSTD_POST_INSTALL += && install_name_tool -change $(build_libdir)/libzstd.1.dylib @rpath/libzstd.1.dylib \
	-add_rpath @executable_path/$(reverse_build_private_libexecdir_rel) $(build_private_libexecdir)/zstd \
	&& codesign -s - -f $(build_private_libexecdir)/zstd
else ifneq (,$(findstring $(OS),Linux FreeBSD))
ZSTD_POST_INSTALL += && $(PATCHELF) $(PATCHELF_SET_RPATH_ARG) '$$$$ORIGIN/$(reverse_build_private_libexecdir_rel)' $(build_private_libexecdir)/zstd
$(build_prefix)/manifest/zstd: | $(PATCHELF_MANIFEST)
endif

$(eval $(call staged-install, \
	zstd,$(ZSTD_SRC_DIR), \
	MAKE_INSTALL,$(ZSTD_BUILD_OPTS) MT=1,, \
	$(ZSTD_POST_INSTALL)))

clean-zstd:
	-rm -f $(BUILDDIR)/$(ZSTD_SRC_DIR)/build-configured $(BUILDDIR)/$(ZSTD_SRC_DIR)/build-compiled
	-if [ -d $(BUILDDIR)/$(ZSTD_SRC_DIR) ]; then $(MAKE) -C $(BUILDDIR)/$(ZSTD_SRC_DIR) $(MAKE_COMMON) $(ZSTD_BUILD_OPTS) clean; fi

get-zstd: $(ZSTD_SRC_FILE)
extract-zstd: $(BUILDDIR)/$(ZSTD_SRC_DIR)/source-extracted
configure-zstd: $(BUILDDIR)/$(ZSTD_SRC_DIR)/build-configured
compile-zstd: $(BUILDDIR)/$(ZSTD_SRC_DIR)/build-compiled
fastcheck-zstd: check-zstd
check-zstd: compile-zstd

else # USE_BINARYBUILDER_ZSTD

$(eval $(call bb-install,zstd,ZSTD,false))
# move from bindir to shlibdir, where we expect to install it
install-zstd: post-install-zstd
uninstall-zstd: pre-uninstall-zstd
post-install-zstd: $(build_prefix)/manifest/zstd $(PATCHELF_MANIFEST)
	mkdir -p $(build_private_libexecdir)/
	[ ! -e $(build_bindir)/zstdmt$(EXE) ] || mv $(build_bindir)/zstdmt$(EXE) $(build_private_libexecdir)/zstdmt$(EXE)
	[ ! -e $(build_bindir)/zstd$(EXE) ] || mv $(build_bindir)/zstd$(EXE) $(build_private_libexecdir)/zstd$(EXE)
	[ -e $(build_private_libexecdir)/zstd$(EXE) ]
	[ -e $(build_private_libexecdir)/zstdmt$(EXE) ]
ifeq ($(OS), Darwin)
	# zstd is relocated from bin/ to libexec/julia/, so its JLL rpath must be updated to keep finding ../libzstd.
	# but this invalidates the existing signature, and macOS can then refuse to launch zstd, so also call codesign.
	for j in zstd zstdmt ; do \
		[ -L $(build_private_libexecdir)/$$j ] && continue; \
		install_name_tool -rpath @executable_path/$(reverse_build_private_libexecdir_rel) @loader_path/$(build_libdir_rel) $(build_private_libexecdir)/$$j 2>/dev/null || true; \
		install_name_tool -rpath @loader_path/$(build_libdir_rel) @executable_path/$(reverse_build_private_libexecdir_rel) $(build_private_libexecdir)/$$j || exit 1; \
		codesign -s - -f $(build_private_libexecdir)/$$j || exit 1; \
	done
else ifneq (,$(findstring $(OS),Linux FreeBSD))
	for j in zstd zstdmt ; do \
		[ -L $(build_private_libexecdir)/$$j ] && continue; \
		$(PATCHELF) $(PATCHELF_SET_RPATH_ARG) '$$ORIGIN/$(reverse_build_private_libexecdir_rel)' $(build_private_libexecdir)/$$j || exit 1; \
	done
endif

pre-uninstall-zstd:
	-rm -f $(build_private_libexecdir)/zstd$(EXE) $(build_private_libexecdir)/zstdmt$(EXE)

endif # USE_BINARYBUILDER_ZSTD
