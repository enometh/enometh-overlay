# Copyright 2024-2026 Gentoo Authors
# Distributed under the terms of the GNU General Public License v2
#
#   Time-stamp: <>
#   Touched: Thu Dec 10 11:50:31 2026 +0530 <enometh@net.meer>
#   Bugs-To: enometh@net.meer
#   Status: Experimental.  Do not redistribute
#   Copyright (C) 2026 Madhu.  All Rights Reserved.
#
# ;madhu 261210 0.30.0 USE_GIT=true

EAPI=8

USE_GIT=true

inherit cmake-multilib

IUSE="examples debug"
# IUSE+="fontconfig monolithic tests emscripten"

DESCRIPTION="Library for rendering music scores"
HOMEPAGE="https://github.com/lenmus/lomse"

if [[ ${USE_GIT} = true ]]; then
	inherit git-r3
	EGIT_COMMIT="2067a01cd652a723e22746683d271b43f8d2ff38"
	EGIT_CLONE_TYPE="shallow"
	EGIT_REPO_URI="https://github.com/lenmus/lomse.git"

	EGIT_OVERRIDE_REPO_LENMUS_LOMSE="file:///build/git-mirror/lomse.git"
else
	SRC_URI="https://github.com/lenmus/lomse/archive/refs/tags/${PV}.tar.gz -> ${P}.tar.gz"
fi

LICENSE="MIT"
SLOT="0"
DEPEND="
	media-libs/fontconfig[${MULTILIB_USEDEP}]
	media-libs/libpng[${MULTILIB_USEDEP}]
	media-libs/vulkan-loader[${MULTILIB_USEDEP}]
	virtual/glu[${MULTILIB_USEDEP}]
	x11-libs/libX11[${MULTILIB_USEDEP}]
"
RDEPEND="${DEPEND}"
KEYWORDS="~amd64"

PATCHES+=( ${FILESDIR}/lomse-0.30.0-fix-gcc.patch
		   ${FILESDIR}/lomse-0.30.0-cmake-use-gnuinstalldirs.patch
		   ${FILESDIR}/lomse-0.30.0-no-dirty-version.patch
		   ${FILESDIR}/lomse-0.30.0-fix-pkgconfig-install.patch
		 )

multilib_src_configure()
{
	local mycmakeargs=(
		-DLOMSE_DEBUG=$(usex debug)
		-DLOMSE_DOWNLOAD_BRAVURA_FONT=OFF
		-DLOMSE_USING_EMSCRIPTEN=OFF
		-DLOMSE_BUILD_TESTS=OFF
		-DLOMSE_ENABLE_FONTCONFIG=ON
		-DLOMSE_ENABLE_PNG=ON
		-DLOMSE_ENABLE_THREADS=ON
		-DLOMSE_RUN_TESTS=OFF
		-DLOMSE_ENABLE_DEBUG_LOGS=OFF
		-DLOMSE_BUILD_EXAMPLE=$(usex examples)
	)
	cmake_src_configure
}

multilib_src_install()
{
	cmake_src_install
}
