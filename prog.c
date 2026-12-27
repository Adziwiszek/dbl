
#include <stdio.h>
#include <stdlib.h>
#include <stdint.h>

typedef intptr_t Value;

#define ACCESS
#define ALLOC_TUPLE
#define ALLOC_INT
#define PRINT_VAL

#define dbl_some_extern
#define dbl_printStrLn
#define dbl_intToString

void x_1ce7(Value x_1ce8) {

Value x_2e2f = ALLOC_TUPLE();

Value x_1cea = ALLOC_TUPLE(x_1cea, x_2e2f);

Value x_2e34 = ACCESS(dbl_intToString, 0);

Value x_2e35 = ACCESS(dbl_intToString, 1);

x_2e34(x_2e35, x_1cea, x_1ce8);

}

void x_1cea(Value x_1ceb) {

Value x_2e31 = ALLOC_TUPLE();

Value x_1ced = ALLOC_TUPLE(x_1ced, x_2e31);

Value x_2e32 = ACCESS(dbl_printStrLn, 0);

Value x_2e33 = ACCESS(dbl_printStrLn, 1);

x_2e32(x_2e33, x_1ced, x_1ceb);

}

void x_1ced(Value x_1cee) {

Value x_1cf5 = ALLOC_INT(0);
PRINT_VAL(x_1cf5);
}


int main() {

Value x_2e2d = ALLOC_TUPLE();

Value x_1ce7 = ALLOC_TUPLE(x_1ce7, x_2e2d);

Value x_2e36 = ACCESS(dbl_some_extern, 0);

Value x_2e37 = ACCESS(dbl_some_extern, 1);

x_2e36(x_2e37, x_1ce7, 42);

}
