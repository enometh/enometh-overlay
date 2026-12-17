# Copyright 1999-2026 Gentoo Authors
# Distributed under the terms of the GNU General Public License v2
# Copyright 1999-2020 Gentoo Authors
# Distributed under the terms of the GNU General Public License v2
#
#   Time-stamp: <2024-01-16 11:17:51 IST>
#   Touched: Tue Apr 30 11:30:19 2019 +0530 <enometh@net.meer>
#   Bugs-To: enometh@net.meer
#   Status: Experimental.  Do not redistribute
#   Copyright (C) 2019 Madhu.  All Rights Reserved.
#
# ;madhu 190430 - 3.32.0 remove autgen,upower,ibus,polkit
# ;madhu 190505 - bump to 3.32.2
# ;madhu 190726; - sync from 3.32.0-r1 -sync gento  build from git. reinstate
#                  everything except audio, automount and orientation
#                  manager
#
# ;madhu 190912 3.34.0 from git
# ;madhu 200228 3.35.2-26-ge7aa245
# ;madhu 200423 3.36.2
# ;madhu 200805 3.37.2
# ;madhu 211229 3.42.1 3.42.1-4-ga7cc5ee
# ;madhu 220417 3.44.0-5-g77f3f66
# ;madhu 221112 3.46.0-3-g6839d77
# ;madhu 240116 3.50.0
# ;madhu 241217 3.54.0-r1 3.54.0-5-g8f778f6
# ;madhu 261217 3.58.0-24-gaef4d1a

EAPI=8
inherit gnome2 toolchain-funcs autotools

USE_GIT=true

if ${USE_GIT} ; then
inherit git-r3
SRC_URI=""
EGIT_REPO_URI=https://gitlab.gnome.org/GNOME/gnome-flashback.git
EGIT_SUBMODULES=(libgnome-volume-control)
EGIT_BRANCH="master" #madhu
fi

# *   EGIT_OVERRIDE_REPO_GNOME_GNOME_FLASHBACK="file:///build/git-mirror/gnome-flashback.git"
# *   EGIT_OVERRIDE_BRANCH_GNOME_GNOME_FLASHBACK
# *   EGIT_OVERRIDE_COMMIT_GNOME_GNOME_FLASHBACK
# *   EGIT_OVERRIDE_COMMIT_DATE_GNOME_GNOME_FLASHBACK

DESCRIPTION="GNOME Flashback session"
HOMEPAGE="https://gitlab.gnome.org/GNOME/gnome-flashback/"

LICENSE="GPL-3+"
SLOT="0"
IUSE="elogind systemd"
REQUIRED_USE="^^ ( elogind systemd )"
KEYWORDS="~amd64 ~riscv"

#	media-sound/pulseaudio[glib]
#	sys-libs/pam

RDEPEND="
	>=x11-libs/gdk-pixbuf-2.32.2:2
	>=x11-libs/gtk+-3.22.0:3[X]
	>=gnome-base/gnome-desktop-43:3=
	>=gnome-base/gnome-panel-3.35.2
	>=media-libs/libcanberra-0.13[gtk3]
	>=dev-libs/glib-2.67.3:2
	>=gnome-base/gsettings-desktop-schemas-3.31.0
	>=sys-auth/polkit-0.97
	>=app-i18n/ibus-1.5.2
	>=sys-power/upower-0.99.0:=
	>=x11-libs/libXrandr-1.5.0
	>=x11-libs/libXxf86vm-1.1.4
	x11-libs/libxcb:=
	x11-libs/libX11
	gnome-base/gdm
	elogind? ( >=sys-auth/elogind-230 )
	systemd? ( >=sys-apps/systemd-230:= )
	net-wireless/gnome-bluetooth:3=
	x11-libs/libXext
	>=x11-libs/libXi-1.6.0
	x11-libs/pango
	x11-libs/libxkbfile
	x11-misc/xkeyboard-config
	x11-libs/libXfixes
	media-libs/alsa-lib
	sys-libs/pam
"
DEPEND="${RDEPEND}
	x11-base/xorg-proto
"
BDEPEND="
	dev-util/gdbus-codegen
	dev-util/glib-utils
	>=sys-devel/gettext-0.19.8
	virtual/pkgconfig
	dev-build/autoconf-archive
"
#  for eautoreconf

RDEPEND="${RDEPEND}
	x11-wm/metacity
	gnome-base/gnome-panel
	gnome-base/gnome-settings-daemon
"

src_prepare() {
	default
#	eaclocal
	eautoreconf
}

src_configure() {
	local myconf=(
		--disable-static
		--without-compiz-session
		$(use_enable systemd systemd-session)
	)

	# Below elogind DESKTOP_* and SCREENSAVER_* pkg-config calls need to match up with
	# what upstream has each version (libsystemd replaced with libelogind). Explicit
	# per-version die to force a manual recheck. Only update the explicit version if the
	# "PKG_CHECK_MODULES([DESKTOP/SCREENSAVER], ...)" blocks did not change; otherwise adjust
	# elogind conditional block below accordingly first.
#	if ver_test ${PV} -ne 3.50.0; then
#		die "Maintainer has not checked over packages MENU pkg-config deps for elogind support"
#	fi

	if use elogind; then
		local pkgconfig="$(tc-getPKG_CONFIG)"

		local desktop_modules="glib-2.0 gio-2.0 gio-unix-2.0 gnome-desktop-3.0 gtk+-3.0 libelogind x11"
		local screensaver_modules="gdm gio-unix-2.0 glib-2.0 gnome-desktop-3.0 gtk+-3.0 libelogind xxf86vm"

		myconf+=(
			DESKTOP_CFLAGS="$(${pkgconfig} --cflags ${desktop_modules})"
			DESKTOP_LIBS="$(${pkgconfig} --libs ${desktop_modules})"
			SCREENSAVER_CFLAGS="$(${pkgconfig} --cflags ${screensaver_modules})"
			SCREENSAVER_LIBS="$(${pkgconfig} --libs ${screensaver_modules})"
		)
	fi

	gnome2_src_configure "${myconf[@]}"
}
