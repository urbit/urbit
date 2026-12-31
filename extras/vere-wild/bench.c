// Build as a noun test in both unmodified stock Vere and wild-only Vere.
#include "noun.h"
#include "jets/w.h"
#include <time.h>

static c3_d adds;

static u3_noun
count_add(u3_noun cor)
{
  adds++;
  return u3wa_add(cor);
}

static c3_d
now_ns(void)
{
  struct timespec ts;
  u3_assert(0 == clock_gettime(CLOCK_PROCESS_CPUTIME_ID, &ts));
  return (c3_d)ts.tv_sec * 1000000000 + ts.tv_nsec;
}

// One untimed warmup, then one batch. Check results and dispatch counts.
#define TIME(name, n, hits, expression) do {                         \
  u3_assert(42 == (expression));                                     \
  c3_d before = adds, start = now_ns();                              \
  for ( c3_w i = 0; i < (n); i++ ) { u3_assert(42 == (expression)); } \
  c3_d elapsed = now_ns() - start;                                   \
  if ( (hits) >= 0 ) u3_assert(adds - before == (c3_d)(hits) * (n)); \
  else u3_assert(adds > before);                                     \
  printf("%s %.2f\n", name, (double)elapsed / (n));                  \
} while (0)

static u3_noun
scope(u3_noun tag, u3_noun body)
{
  return u3nt(11, u3k(tag), body);
}

// Run precompiled programs inside one child road. In particular, exclude
// formula lookup, creation of the road, and promotion of its caches.
static u3_noun
micro(u3_noun arg)
{
  u3_noun tag = u3h(arg), cor = u3t(arg);
  u3_noun con = u3nc(1, 42), jet = u3nq(9, 2, 0, 1);
  u3_noun hint = scope(tag, u3k(con)), call = scope(tag, u3k(jet));
  u3p(u3n_prog) plain = u3n_find(0, con), wrapped = u3n_find(0, hint);
  u3p(u3n_prog) kick = u3n_find(0, jet), entry = u3n_find(0, call);
  TIME("constant", 2000000, 0, u3n_burn(plain, 0));
  TIME("hint", 2000000, 0, u3n_burn(wrapped, 0));
  TIME("hint_add", 400000, 1, u3n_burn(entry, u3k(cor)));

  // Isolate the repeated kick by holding one scope open for the batch.
#if U3_WILD_ONLY
  u3_assert(u3_nul == u3R->wil);
  u3R->wil = u3j_wild(u3t(u3t(tag)));
#endif
  TIME("add", 400000, 1, u3n_burn(kick, u3k(cor)));
#if U3_WILD_ONLY
  u3z(u3R->wil);
  u3R->wil = u3_nul;
#endif
  u3z(con); u3z(hint); u3z(call); u3z(jet); u3z(arg);
  return 0;
}

static u3_noun
wish(void)
{
  // u3v_wish_w only populates the result cache on the home road.
  u3_noun res = u3m_soft(0, u3v_wish_w, u3i_string("(add 20 22)"));
  u3_assert(0 == u3h(res));
  u3_noun val = u3k(u3t(res));
  u3z(res);
  return val;
}

static u3_noun
poke(void)
{
  // Discard the product so each event starts from the same kernel.
  u3_noun res = u3m_soft(0, u3v_poke, u3nq(0, 0, c3__wack, 42));
  u3_assert(0 == u3h(res) && 0 == u3h(u3t(res)));
  u3z(res);
  return 42;
}

int
main(int argc, char** argv)
{
  if ( argc == 1 ) return 0;  // Zig runs the test during the build.
  u3m_boot_lite(1u << 31);
  u3C.wag_h |= u3o_hashless;
  for ( c3_l i = 1; i < u3D.len_l; i++ ) {
    u3j_harm* arm = u3D.ray_u[i].arm_u;
    if ( arm && arm->fun_f == u3wa_add ) arm->fun_f = count_add;
  }
  u3_noun jam = u3m_file(argv[1]);
  u3_assert(c3y == u3v_boot_lite(u3s_cue_atom(jam)));
  u3z(jam);

  u3_noun wis = u3n_nock_on(u3k(u3A->roc), u3k(u3x_at(10, u3A->roc)));
  u3_noun fol = u3h(wis), tag, op, clue;
  do {
    u3_assert(c3y == u3r_pq(fol, 11, &tag, &fol));
  } while ( c3n == u3r_pq(tag, c3__wild, &op, &clue) );
  u3_assert(1 == op);
  u3_noun gate = u3v_wish("add");
  u3_noun cor = u3nt(u3k(u3h(gate)), u3nc(20, 22), u3k(u3x_at(7, gate)));
  u3_noun bare = u3nc(1, 42), scoped = scope(tag, u3k(bare));
  u3_noun fun = u3v_wish("|=  n=@  =|  a=@  |-  ^-  @  ?:  =(a n)  a  $(a (add a 1))");
  u3_noun loop = u3nt(u3k(u3h(fun)), 42, u3k(u3x_at(7, fun)));
  u3_noun run = scope(tag, u3nq(9, 2, 0, 1));
  u3z(fun);
  u3_assert(42 == wish());
  fprintf(stderr, "clue mug=%x entries=%u cold=%u\n", u3r_mug(clue),
          (unsigned)u3qb_lent(clue), (unsigned)u3h_wyt(u3R->jed.cod_p));
#if U3_WILD_ONLY
  u3_assert(!u3R->jed.cod_p);
  c3_d builds = u3D.bld_d, entries = u3D.wil_d;
#else
  u3_assert(u3h_wyt(u3R->jed.cod_p));
#endif
  u3_assert(0 == u3m_soft_sure(micro, u3nc(u3k(tag), cor)));
  TIME("road", 20000, 0, u3m_soft_nock(0, u3k(bare)));
  TIME("road_hint", 20000, 0, u3m_soft_nock(0, u3k(scoped)));
  TIME("loop", 5000, 42, u3m_soft_nock(u3k(loop), u3k(run)));
  TIME("poke", 1000, 0, poke());
  TIME("wish", 30, -1, wish());
  u3z(loop); u3z(run);
#if U3_WILD_ONLY
  fprintf(stderr, "entries=%llu rebuilds=%llu\n",
          (unsigned long long)(u3D.wil_d - entries),
          (unsigned long long)(u3D.bld_d - builds));
  u3_assert(builds == u3D.bld_d && u3D.wil_d - entries >= 2400000);
#endif
  u3z(bare); u3z(scoped); u3z(wis); u3z(gate);
  return 0;
}
