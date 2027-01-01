// SPDX-FileCopyrightText: 2027 Sören Tempel <soeren+git@soeren-tempel.net>
//
// SPDX-License-Identifier: GPL-3.0-only

extern int myfunc(void);

static int retVal = 0;

int main(void) {
	int r = myfunc();
	return r + retVal;
}
