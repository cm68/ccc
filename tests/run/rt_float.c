/*
 * Float support on the float.s representation.
 *
 * This test only runs in the ccc path: the host compiler has IEEE
 * float/double, not the 32-bit long representation `<float.h>` gives
 * ccc.  It covers arithmetic and comparisons, float parameters and
 * returns, member access through a pointer, and the float-aware
 * formatted I/O supplied by libfloat.a.
 */
#include "rt.h"

#ifdef RT_CCC
#include <float.h>
#include <stdio.h>
#include <string.h>

static float
addf(float x, float y)
{
	return x + y;
}

struct foo {
	float k;
	int i;
};

static int
bits(int n, long got, long want)
{
	return got == want ? 0 : n;
}

int
main(void)
{
	float a, b, c, x, y;
	char buf[80];
	struct foo f;
	struct foo *p;
	long vargs[2];

	a = 1.0;
	b = 2.0;

	CHECK(1, a + b, 3.0);
	CHECK(2, a - b, -1.0);
	CHECK(3, b * 3.0, 6.0);
	CHECK(4, 10.0 / 4.0, 2.5);
	CHECK(5, -a, -1.0);
	if (bits(6, 1.0 / 3.0, 0x3FAAAAABL)) return 6;
	if (bits(7, 0.1, 0x3DCCCCCDL)) return 7;
	if (bits(8, 10.0, 0x44A00000L)) return 8;

	CHECK(9, a < b, 1);
	CHECK(10, a <= a, 1);
	CHECK(11, b > a, 1);
	CHECK(12, b >= b, 1);
	CHECK(13, a == a, 1);
	CHECK(14, a != b, 1);
	CHECK(15, a == b, 0);

	CHECK(16, addf(a, b), 3.0);

	f.k = 1.0;
	f.i = 2;
	p = &f;
	CHECK(17, a + p->k, 2.0);

	sprintf(buf, "%f", 1.5);
	CHECK(18, strcmp(buf, "1.500000"), 0);
	sprintf(buf, "%.2f %e %g", 123.456, 123.456, 123.456);
	CHECK(19, strcmp(buf, "123.46 1.234560e+02 123.456"), 0);
	sprintf(buf, "%10.3f", 1.5);
	CHECK(20, strcmp(buf, "     1.500"), 0);
	sprintf(buf, "%g", 1000000.0);
	CHECK(21, strcmp(buf, "1e+06"), 0);
	vargs[0] = a;
	vargs[1] = a;
	vsprintf(buf, "%.1f %g", vargs);
	CHECK(22, strcmp(buf, "1.0 1"), 0);

	x = y = 0.0;
	CHECK(23, sscanf("1.5 -2.25e2", "%f %f", &x, &y), 2);
	if (bits(24, x, 0x41C00000L)) return 24;
	if (bits(25, y, 0xC8E10000L)) return 25;

	c = 1.0 / 3.0;
	if (bits(26, c, 0x3FAAAAABL)) return 26;
	return 0;
}
#else
int
main(void)
{
	return 0;
}
#endif

/* vim: set tabstop=4 shiftwidth=4 noexpandtab: */
