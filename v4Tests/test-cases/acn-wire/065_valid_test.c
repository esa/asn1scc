/* The answer of the validator for the values of 065_valid_test.py (types: 065_valid.asn1), as "<value> valid|invalid"
   (065_valid_expected.txt). Run by v4Tests/scripts/runWireTests.sh with -typePrefix ASN1SCC_. */
#include <stdio.h>
#include "065_valid.h"

#define V(NAME, T, ...) do { \
    static const ASN1SCC_##T v = __VA_ARGS__; int err = 0; \
    flag good = ASN1SCC_##T##_IsConstraintValid(&v, &err); \
    printf("%s %s\n", NAME, good ? "valid" : "invalid"); \
    if (good != (err == 0)) { printf("FAILED: error code %d\n", err); return 1; } } while (0)
#define P(X) {.kind = Ch_p_PRESENT, .u = {.p = X}}
#define Q {.kind = Ch_q_PRESENT, .u = {.q = TRUE}}
#define R(...) {.kind = Ch_r_PRESENT, .u = {.r = __VA_ARGS__}}
#define L(N, ...) {.nCount = N, .arr = {__VA_ARGS__}}

int main(void) {
    V("A1.ok", A1, {.b = TRUE, .c = 2});
    V("A1.c", A1, {.b = TRUE, .c = 9});
    V("A2.ok", A2, {.b = TRUE, .c = 2, .d = {.a = 1}});
    V("A2.c", A2, {.b = TRUE, .c = 9, .d = {.a = 1}});
    V("A2.d", A2, {.b = TRUE, .c = 2, .d = {.a = 9}});
    V("A3.none", A3, {.b = {.a = TRUE}});
    V("A3.ok", A3, {.b = {.a = TRUE}, .c = 0, .s = "ab", .exist = {.c = 1, .s = 1}});
    V("A3.c", A3, {.b = {.a = TRUE}, .c = 9, .exist = {.c = 1}});
    V("A3.long", A3, {.b = {.a = TRUE}, .s = "abc", .exist = {.s = 1}});
    V("A3.empty", A3, {.b = {.a = TRUE}, .s = "", .exist = {.s = 1}});
    V("T1.ok", T1, {.c = 2, .o = L(2, 1, 2), .e = En_e2, .z = TRUE, .exist = {.c = 1}});
    V("T1.none", T1, {.o = L(2, 1, 2), .e = En_e2, .z = TRUE});
    V("T1.c", T1, {.c = 9, .o = L(2, 1, 2), .e = En_e2, .z = TRUE, .exist = {.c = 1}});
    V("T1.c20", T1, {.c = 20, .o = L(2, 1, 2), .e = En_e2, .z = TRUE, .exist = {.c = 1}});
    V("T1.o", T1, {.o = L(5, 1, 2, 3, 4, 5), .e = En_e2, .z = TRUE});
    V("T1.e", T1, {.o = L(2, 1, 2), .e = En_e4, .z = TRUE});
    V("T2.ok", T2, L(2, 1, 2));
    V("T2.bad", T2, L(2, 1, 9));
    V("T3.c", T3, {.kind = T3_c_PRESENT, .u = {.c = 2}});
    V("T3.c9", T3, {.kind = T3_c_PRESENT, .u = {.c = 9}});
    V("T3.d", T3, {.kind = T3_d_PRESENT, .u = {.d = 9}});
    V("T3.d7", T3, {.kind = T3_d_PRESENT, .u = {.d = 7}});
    V("T3.e", T3, {.kind = T3_e_PRESENT, .u = {.e = En_e1}});
    V("T3.e4", T3, {.kind = T3_e_PRESENT, .u = {.e = En_e4}});
    V("T3.o", T3, {.kind = T3_o_PRESENT, .u = {.o = L(2, 1, 2)}});
    V("T3.o5", T3, {.kind = T3_o_PRESENT, .u = {.o = L(5, 1, 2, 3, 4, 5)}});
    V("T4.none", T4, {.exist = {.a = 0}});
    V("T4.ok", T4, {.a = 0, .b = 0.0, .f = TRUE, .d = 3, .exist = {.a = 1, .b = 1, .f = 1, .d = 1}});
    V("T4.a", T4, {.a = 5, .exist = {.a = 1}});
    V("T4.b", T4, {.b = 2.0, .exist = {.b = 1}});
    V("T4.f", T4, {.f = FALSE, .exist = {.f = 1}});
    V("T4.d", T4, {.d = 2, .exist = {.d = 1}});
    V("T4.d0", T4, {.d = 0, .exist = {.d = 1}});
    V("B1.ok", B1, {.s = "AB", .t = "AC", .exist = {.s = 1, .t = 1}});
    V("B1.s", B1, {.s = "AC", .exist = {.s = 1}});
    V("B1.t", B1, {.t = "AB", .exist = {.t = 1}});
    V("B3.ok", B3, L(1, "AB"));
    V("B3.bad", B3, L(2, "AB", "AD"));
    V("C1.ok", C1, {.x = 2, .w = 7});
    V("C1.x", C1, {.x = 3, .w = 7});
    V("C1.y", C1, {.x = 2, .y = TRUE, .w = 7, .exist = {.y = 1}});
    V("C1.w", C1, {.x = 2, .w = 8});
    V("C2.ok", C2, {.c = {.x = 2, .y = FALSE, .w = 7, .exist = {.y = 1}}});
    V("C2.y", C2, {.c = {.x = 2, .w = 7}});
    V("C2.w", C2, {.c = {.x = 2, .y = TRUE, .w = 8, .exist = {.y = 1}}});
    V("C2.x", C2, {.c = {.x = 5, .y = TRUE, .w = 7, .exist = {.y = 1}}});
    V("C3.left", C3, {.x = 1, .w = 7});
    V("C3.right", C3, {.x = 3, .y = TRUE, .w = 7, .exist = {.y = 1}});
    V("C3.none", C3, {.x = 3, .w = 7});
    V("D1.size", D1, L(1, 3));
    V("D1.elem", D1, L(2, 1, 0));
    V("D1.none", D1, L(2, 1, 3));
    V("D2.size", D2, L(1, 3));
    V("D2.elem", D2, L(2, 1, 0));
    V("D2.none", D2, L(2, 1, 3));
    V("D3.ok", D3, L(2, 1, 0));
    V("D3.size", D3, L(3, 1, 0, 0));
    V("D3.elem", D3, L(2, 1, 3));
    V("D4.ok", D4, L(2, 1, 0));
    V("D4.size", D4, L(1, 1));
    V("D4.elem", D4, L(2, 1, 3));
    V("D5.ok", D5, {.d = L(2, 1, 0)});
    V("D5.elem", D5, {.d = L(2, 1, 3)});
    V("D6.ok", D6, L(2, 1, 3));
    V("D6.elem", D6, L(2, 1, 1));
    V("D6.size", D6, L(4, 3, 3, 3, 3));
    V("D7.ok", D7, L(1, En_e2));
    V("D7.bad", D7, L(2, En_e1, En_e4));
    V("D8.ok", D8, L(1, {.x = 1, .w = 0}));
    V("D8.bad", D8, L(1, {.x = 2, .w = 0}));
    V("Ch.p", Ch, P(2));
    V("Ch.p9", Ch, P(9));
    V("Ch.r9", Ch, R(L(1, 9)));
    V("E1.p", E1, P(1));
    V("E1.p3", E1, P(3));
    V("E1.q", E1, Q);
    V("E1.r", E1, R(L(1, 3)));
    V("E2.none", E2, {.exist = {.c = 0}});
    V("E2.p", E2, {.c = P(1), .exist = {.c = 1}});
    V("E2.p3", E2, {.c = P(3), .exist = {.c = 1}});
    V("E2.q", E2, {.c = Q, .exist = {.c = 1}});
    V("E3.ok", E3, L(2, Q, P(1)));
    V("E3.p3", E3, L(2, Q, P(3)));
    V("E4.p1", E4, P(1));
    V("E4.p2", E4, P(2));
    V("E4.p3", E4, P(3));
    V("E4.r", E4, R(L(2, 1, 1)));
    V("E5.z", E5, {.kind = E5_z_PRESENT, .u = {.z = TRUE}});
    V("E5.a", E5, {.kind = E5_s_PRESENT, .u = {.s = {.a = FALSE, .exist = {.a = 1}}}});
    V("E5.none", E5, {.kind = E5_s_PRESENT, .u = {.s = {.exist = {.a = 0}}}});
    V("G1.ok", G1, {.o = 1});
    V("G1.o", G1, {.o = 9});
    return 0;
}
