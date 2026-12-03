# Copyright 1999-2026 Gentoo Authors
# Distributed under the terms of the GNU General Public License v2
#
#   Time-stamp: <>
#   Touched: Fri Nov 13 11:40:26 2026 +0530 <enometh@net.meer>
#   Bugs-To: enometh@net.meer
#   Status: Experimental.  Do not redistribute
#   Copyright (C) 2026 Madhu.  All Rights Reserved.
#
# ;madhu 261113 1.1.25 handle unpack glitch, co-exist with mlocate,updatedb.plocate

EAPI=8

inherit greadme linux-info meson systemd

DESCRIPTION="Posting locate is a much faster locate"
HOMEPAGE="https://plocate.sesse.net/"
SRC_URI="https://plocate.sesse.net/download/${P}.tar.gz"

# GPL-2 for updatedb
# GPL-2+ for plocate itself
LICENSE="GPL-2 GPL-2+"
SLOT="0"
KEYWORDS="amd64 ~arm arm64 ~x86"
IUSE="+io-uring selinux"

# 	!sys-apps/mlocate
RDEPEND="
	acct-group/locate
	app-arch/zstd:=
	io-uring? ( sys-libs/liburing:= )
"

DEPEND="${RDEPEND}"
RDEPEND+=" selinux? ( sec-policy/selinux-slocate )"

PATCHES=(
$FILESDIR/0001-meson-use-feature-option-for-libiouring.patch
$FILESDIR/0002-io_uring_engine-Fix-stat.h-include.patch
$FILESDIR/0003-meson-install-cron-scripts-under-sysconfdir-not-etc.patch
$FILESDIR/0004-meson-put-UPDATEDB_CONF-under-sysonfdir-instead-of-e.patch
)

pkg_setup() {
	if use io-uring && linux_config_exists; then
		if ! linux_chkconfig_present IO_URING; then
			ewarn "CONFIG_IO_URING must be enabled for USE=io-uring"
		fi
	fi
}

src_unpack() {
	mkdir -pv ${P}
	tar xvfz ${DISTDIR}/${P}.tar.gz -C ${P}
}

#src_prepare() {
#	# We'll install the manpage ourself to locate.1
#	sed -i "/install_man('plocate.1')/d" meson.build || die
#	default
#}

src_configure() {
	local emesonargs=(
		-Dupdatedb_progname=updatedb.plocate
		-Dlocategroup=locate
		-Dinstall_systemd=true
		-Dinstall_cron=false
		-Dsystemunitdir="$(systemd_get_systemunitdir)"
		"$(meson_feature io-uring use_libiouring)"
	)
	meson_src_configure
}

src_install() {
	meson_src_install
	dodoc README NEWS
#	newman "${S}"/${PN}.1 locate.1
#	dosym plocate /usr/bin/locate

	insinto /etc
	newins "${FILESDIR}"/updatedb.plocate-1.1.25.conf updatedb.plocate.conf
	doins "${FILESDIR}"/plocate-cron.conf
	fperms 0644 /etc/{updatedb.plocate,plocate-cron}.conf

	insinto /etc/cron.daily
	# Ensure that the cron file has the same name as the
	# systemd-timer, to avoid plocate being run twice daily on systems
	# with a systemd compatiblity layer. See also bug #780351.
	newins "${FILESDIR}"/plocate.cron plocate-updatedb
	fperms 0755 /etc/cron.daily/plocate-updatedb

	systemd_dounit "${BUILD_DIR}"/${PN}-updatedb.service "${S}"/${PN}-updatedb.timer

	greadme_stdin <<-EOF
	The database for the locate command is generated daily by a cron job or systemd timer,
	if you install for the first time you can run the updatedb command manually now.

	Note that the /etc/updatedb.conf file is generic, please customize it to your system requirements.
EOF
}
