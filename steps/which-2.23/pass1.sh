# SPDX-FileCopyrightText: 2022 Andrius Štikonas <andrius@stikonas.eu>
#
# SPDX-License-Identifier: GPL-3.0-or-later

src_unpack() {
    default
    mv cwm4* cwm4
}

src_prepare() {
    default
    rm -rf cwm4
    ln -s ../cwm4 cwm4
    rm -f configure Makefile.in aclocal.m4 which.1 which.info
    cp cwm4/templates/autogen_versions .
    touch ChangeLog which.1 m4/submodules.m4 version.texi
    cwm4/scripts/bootstrap.sh
    sed -i 's/@CW_SUBDIRS@//' Makefile.in
}

src_configure() {
    ./configure --prefix="${PREFIX}"
}

src_compile() {
    make "${MAKEJOBS}" MAKEINFO=true
    touch which.info
}

src_install() {
    make install MAKEINFO=true DESTDIR="${DESTDIR}"

    rm "${DESTDIR}/${PREFIX}/share/man/man1/which.1"
}
