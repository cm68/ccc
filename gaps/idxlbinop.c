/*
 * A bare INDEX on the LEFT of a binary operator that does not fold it.
 *
 * A local array's name is its address.  PLUS folds (I,N) into an INDEX of
 * its own and a comparison forms the address through NR_ADDR, but AND, OR,
 * XOR, both shifts, *, / and % have no (I,x) rule and no fixup either, so
 * nothing matched: "no rule could build code for" - and, when the value was
 * being stored, no diagnostic at all.
 *
 * The kernel hit it holding a segment number as (UINT)ptr >> 12 with the
 * pointer an array in a struct, and stored 0x6c - the low byte of the
 * address the store was aimed at.
 */
typedef unsigned int UINT;
typedef unsigned char UINT8;

struct buf {
	UINT8 flags;
	UINT blk;
	char *bdata;
	UINT8 xmem;
};

struct slot {
	struct buf *b;
	char *wdata;
	UINT8 wxmem;
	char data[512];
};

f(b, sl)
	struct buf *b;
	struct slot *sl;
{
	b->xmem = (UINT8)((UINT)sl->data >> 12);
	return 0;
}

g(b, sl)
	struct buf *b;
	struct slot *sl;
{
	b->blk = (UINT)sl->data & 0xfff;
	b->blk = (UINT)sl->data | 1;
	b->blk = (UINT)sl->data ^ 1;
	b->blk = (UINT)sl->data << 2;
	b->blk = (UINT)sl->data * 3;
	b->blk = (UINT)sl->data / 3;
	b->blk = (UINT)sl->data % 3;
	return 0;
}
