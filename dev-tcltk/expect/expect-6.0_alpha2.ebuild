# Copyright 1999-2026 Gentoo Authors
# Distributed under the terms of the GNU General Public License v2
#
#   Time-stamp: <>
#   Touched: Fri Dec 04 08:40:11 2026 +0530 <enometh@net.meer>
#   Bugs-To: enometh@net.meer
#   Status: Experimental.  Do not redistribute
#   Copyright (C) 2026 Madhu.  All Rights Reserved.
#
# ;madhu 261204 6.0a2

EAPI=8

inherit autotools edo flag-o-matic

# FIXME: PV -> MY_PV  = 6.0_alpha2 -> 6.0a2
MY_PV=6.0a2
MY_P="${PN}-${MY_PV}"
DESCRIPTION="tool for automating interactive applications"
HOMEPAGE="https://core.tcl-lang.org/expect/index"
SRC_URI="https://github.com/tcltk-depot/expect/archive/refs/tags/v${MY_PV}.tar.gz -> ${P}.tar.gz"
S="${WORKDIR}"/${MY_P}

LICENSE="BSD"
SLOT="0"
KEYWORDS="~alpha amd64 arm arm64 ~hppa ~loong ~m68k ~mips ppc ppc64 ~riscv ~s390 ~sparc x86 ~x64-macos ~x64-solaris"
IUSE="debug doc test threads"
RESTRICT="!test? ( test )"

DEPEND=">=dev-lang/tcl-8.2:=[threads(+)?]"
RDEPEND="${DEPEND}"
BDEPEND="test? ( dev-util/dejagnu )"

# PATCHES=( "${FILESDIR}"/${P}-examples.patch )

src_prepare() {
	default
#	eautoconf
}

src_configure() {

	# --disable-64bit \
	# the 64bit flag is useless ... it only adds 64bit compiler flags
	# (like -m64) which the target toolchain should already handle
	econf \
		--cache-file="${S}"/config.cache \
		--with-tcl="${EPREFIX}/usr/$(get_libdir)" \
		--enable-shared \
		$(use_enable threads) \
		$(use_enable debug symbols mem)
}

expect_make_var() {
	touch pkgIndex.tcl-hand || die
	printf 'all:;echo $('$1')\ninclude Makefile' | emake --no-print-directory -s -f -
	rm -f pkgIndex.tcl-hand || die
}

src_install() {
	default

	mv -fv ${ED}/usr/bin/mkpasswd{,-expect} || die
	mv -fv ${ED}/usr/share/man/man1/mkpasswd{,-expect}.1
	if use doc ; then
		docinto examples

		edo dodoc \
			example/README \
			$(printf 'example/%s ' $(expect_make_var _SCRIPTS)) \
			$(printf 'example/%s.man ' $(expect_make_var _SCRIPTS_MANPAGES))
	fi
}
