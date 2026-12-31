// SPDX-FileCopyrightText: 2026 Sören Tempel <soeren+git@soeren-tempel.net>
//
// SPDX-License-Identifier: GPL-3.0-only

#include <stddef.h>

#define assert(x) \
	((void)((x) || (__assert_fail(),0)))

_Noreturn void __assert_fail(void)
{
	__builtin_unreachable();
}

static int z = 0;

unsigned entry(unsigned a) {
	int x;

	// TODO: This test is flaky if the RNG generates a == 42.
	if (a == 42) {
		x = 42;
	} else {
		x = 23;
		z = x;
	}

	if (x == 42) {
		assert(z == 0);
	}
	return 0;
}
