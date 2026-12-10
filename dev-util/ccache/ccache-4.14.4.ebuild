# Copyright 1999-2026 Gentoo Authors
# Distributed under the terms of the GNU General Public License v2
#
#   Time-stamp: <>
#   Touched: Thu Dec 10 14:37:35 2026 +0530 <enometh@net.meer>
#   Bugs-To: enometh@net.meer
#   Status: Experimental.  Do not redistribute
#   Copyright (C) 2026 Madhu.  All Rights Reserved.
#
# ;madhu 261210 4.14.4 - remove gentoo doc/verify, cruft put dev-libs/expected under the test flag, remove hard version on xxxhash

EAPI=8
# XXX: We don't use CCACHE_* for these vars like we do in e.g. cmake/libabigail/qemu
# because Portage unsets them. Aaaah!
#
inherit cmake toolchain-funcs flag-o-matic prefix

DESCRIPTION="Fast compiler cache"
HOMEPAGE="https://ccache.dev/"
SRC_URI="https://github.com/ccache/ccache/releases/download/v${PV}/${P}.tar.xz"

LICENSE="GPL-3+ || ( CC0-1.0 Apache-2.0 )"
LICENSE+=" elibc_mingw? ( LGPL-3 ISC PSF-2 )"
SLOT="0"
KEYWORDS="~alpha ~amd64 ~arm ~arm64 ~hppa ~mips ~ppc ~ppc64 ~riscv ~s390 ~sparc ~x86"
# Enable 'static-c++' by default to make 'gcc' ebuild Just Work: bug #761220
IUSE="doc http redis +static-c++ test"
RESTRICT="!test? ( test )"

DEPEND="
	>=app-arch/zstd-1.3.4:=
	!static-c++? (
		>=dev-libs/libfmt-8.0.0:=
		http? ( >=dev-cpp/cpp-httplib-0.20.0:= )
	)
	>=dev-libs/blake3-1.8.2:=
	dev-libs/xxhash
	redis? ( >=dev-libs/hiredis-1.4.1:= )
"
RDEPEND="
	${DEPEND}
	dev-util/shadowman
	sys-apps/gentoo-functions
"
# Needed for eselect calls in pkg_*
IDEPEND="dev-util/shadowman"

# clang-specific tests use dev-libs/elfutils to compare objects for equality.
# Let's pull in the dependency unconditionally.
BDEPEND="
	doc? ( dev-ruby/asciidoctor )
	test? (
		>=dev-cpp/doctest-2.5.3
		dev-libs/elfutils
		dev-cpp/expected
	)
"

DOCS=( doc/{authors,manual,news}.adoc CONTRIBUTING.md README.md )

src_prepare() {
	cmake_src_prepare

	cp "${FILESDIR}"/ccache-config-3 ccache-config || die
	eprefixify ccache-config
}

src_configure() {
	# Mainly used in tests
	tc-export CC OBJDUMP

	local mycmakeargs=(
		-DENABLE_DOCUMENTATION=$(usex doc)
		-DENABLE_TESTING=$(usex test)
		-DDEPS=LOCAL
		-DHTTP_STORAGE_BACKEND=$(usex http)
		-DREDIS_STORAGE_BACKEND=$(usex redis)
	)

	# Avoid dependency on libstdc++.so. Useful for cases when
	# we would like to use ccache to build older gcc which injects
	# into ccache locally built (possibly outdated) libstdc++
	# See bug #761220 for examples.
	#
	# Ideally gcc should not use LD_PRELOAD to avoid this type of failure.
	if use static-c++ ; then
		append-ldflags -static-libstdc++

		mycmakeargs+=( -DDEP_FMT=BUNDLED )
		use http && mycmakeargs+=( -DDEP_CPPHTTPLIB=BUNDLED )
	fi

	cmake_src_configure
}

src_install() {
	cmake_src_install

	dobin ccache-config
	insinto /usr/share/shadowman/tools
	newins - ccache <<<"${EPREFIX}/usr/lib/ccache/bin"
}

pkg_prerm() {
	if [[ -z ${REPLACED_BY_VERSION} && -z ${ROOT} ]] ; then
		eselect compiler-shadow remove ccache
	fi
}

pkg_postinst() {
	if [[ -z ${ROOT} ]] ; then
		eselect compiler-shadow update ccache
	fi
}
