# SPDX-FileCopyrightText: 2027 Sören Tempel <soeren+git@soeren-tempel.net>
#
# SPDX-License-Identifier: GPL-3.0-only
.POSIX:

main.ar: main.qbe myfunc.qbe
.qbe.ar:
	scc-ar -r $@ $^

.c.qbe:
	cproc -emit-qbe $<

.SUFFIXES: .ar .qbe .c
