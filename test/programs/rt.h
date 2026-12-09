/* A tiny runtime for the test programs: output through the virt UART. */
void putch(char c);
void puts_(const char *s);
void puthex(unsigned v);
void *memcpy(void *d, const void *s, unsigned n);
void *memset(void *d, int c, unsigned n);
