/* Startup code and C library hooks for the MPS2 AN385 (Cortex-M3) under
   QEMU: the vector table, the reset handler, and newlib's _write and _exit
   (output to UART0, exit through semihosting so QEMU stops). */
#include <stdint.h>

extern uint32_t _sidata, _sdata, _edata, _sbss, _ebss, _estack;
int main(int argc, char **argv);

#define UART0_DATA (*(volatile uint32_t *)0x40004000)
#define UART0_STATE (*(volatile uint32_t *)0x40004004)
#define UART0_CTRL (*(volatile uint32_t *)0x40004008)

static void semihosting_exit(int code) {
    /* SYS_EXIT_EXTENDED with ADP_Stopped_ApplicationExit. */
    uint32_t block[2] = {0x20026, (uint32_t)code};
    register uint32_t r0 __asm__("r0") = 0x20;
    register uint32_t *r1 __asm__("r1") = block;
    __asm__ volatile("bkpt 0xab" : : "r"(r0), "r"(r1) : "memory");
    for (;;) {
    }
}

void Reset_Handler(void) {
    uint32_t *src = &_sidata;
    for (uint32_t *dst = &_sdata; dst < &_edata;) *dst++ = *src++;
    for (uint32_t *dst = &_sbss; dst < &_ebss;) *dst++ = 0;
    UART0_CTRL |= 1; /* transmit enable */
    static char *argv[] = {"firmware", 0};
    semihosting_exit(main(1, argv));
}

int _write(int fd, const char *p, int n) {
    (void)fd;
    for (int i = 0; i < n; i++) {
        while (UART0_STATE & 1) {
        }
        UART0_DATA = (uint8_t)p[i];
    }
    return n;
}

void _exit(int code) { semihosting_exit(code); }

/* The rest of what newlib asks of the system: no files, no processes. */
struct stat;
int _close(int fd) { (void)fd; return -1; }
int _fstat(int fd, struct stat *st) { (void)fd; (void)st; return -1; }
int _isatty(int fd) { return fd < 3; }
int _lseek(int fd, int off, int how) { (void)fd; (void)off; (void)how; return -1; }
int _read(int fd, char *p, int n) { (void)fd; (void)p; (void)n; return 0; }
int _getpid(void) { return 1; }

/* The C library's own heap (its stdio buffers), after the program's data. */
extern char end;
void *_sbrk(int n) {
    static char *top = &end;
    char *p = top;
    top += n;
    return p;
}
int _kill(int pid, int sig) { (void)pid; (void)sig; semihosting_exit(134); return -1; }

static void hang(void) {
    for (;;) {
    }
}

__attribute__((section(".vectors"), used)) static const void *vectors[16] = {
    &_estack, Reset_Handler, hang, hang, hang, hang, hang, 0, 0, 0, 0, hang, hang, 0, hang, hang,
};
