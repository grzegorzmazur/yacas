# Copyright 1999-2017 Gentoo Foundation
# Distributed under the terms of the GNU General Public License v2
# $Id$

EAPI=6

CMAKE_IN_SOURCE_BUILD=0

inherit java-pkg-opt-2 cmake-utils

DESCRIPTION="General purpose computer algebra system"
HOMEPAGE="http://www.yacas.org/"
SRC_URI="https://codeload.github.com/grzegorzmazur/${PN}/tar.gz/v${PV} -> ${P}.tar.gz"

SLOT="0/1"
LICENSE="LGPL-2.1+"
KEYWORDS="~amd64 ~x86"
IUSE="doc gui java static-libs"

DEPEND="
	doc? ( dev-python/sphinx )
	gui? (	>=dev-qt/qtbase-6.4:6[cups,gui,widgets]
			>=dev-qt/qtsvg-6.4:6
			>=dev-qt/qtwebchannel-6.4:6
			>=dev-qt/qtwebengine-6.4:6[widgets] )
	java? ( >=virtual/jdk-1.6 )"
RDEPEND="java? ( >=virtual/jre-1.6 )"

src_configure() {
	local mycmakeargs=(
		-DENABLE_DOCS=$(usex doc)
		-DENABLE_CYACAS_GUI=$(usex gui)
		-DENABLE_JYACAS=$(usex java)
	)
	cmake-utils_src_configure
}
