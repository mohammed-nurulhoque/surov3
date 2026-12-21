// SuroV3 / 5A-75B v8.2. CPU-rendered 128x64 graphics, no floating point.
#include "soc.h"

static uint8_t fb[8][128];
static unsigned toggle;

static void wait_ticks(uint32_t ticks) {
  uint32_t start = MTIME;
  while ((uint32_t)(MTIME - start) < ticks) {}
}

static void send(unsigned byte, unsigned data) {
  while (GPIO_IN & 1) {}
  toggle ^= 1u << 10;
  GPIO_OUT = toggle | (1u << 9) | (data << 8) | byte;
}

static void init(void) {
  // SSD1315, page addressing, internal charge pump, moderate contrast.
  static const uint8_t setup[] = {
    0xae,0xd5,0x80,0xa8,63,0xd3,0,0x40,0x8d,0x14,0x20,2,
    0xa1,0xc8,0xda,0x12,0x81,0x70,0xd9,0xf1,0xdb,0x30,0xa4,0xa6
  };
  wait_ticks(SOC_CLOCK_HZ / 50); // reset is low from configuration
  GPIO_OUT = 1u << 9;
  wait_ticks(SOC_CLOCK_HZ / 100);
  for (unsigned i = 0; i < sizeof setup; i++) send(setup[i], 0);
}

static void present(void) {
  for (int p = 0; p < 8; p++) {
    send(0xb0 + p, 0);
    send(0, 0);
    send(0x10, 0);
    for (int x = 0; x < 128; x++) send(fb[p][x], 1);
  }
}

// Quarter-wave table, 256 angular steps, Q7.
static int wave(unsigned a) {
  static const uint8_t q[] = {
    0,3,6,9,13,16,19,22,25,28,31,34,37,40,43,46,
    49,52,55,58,60,63,66,68,71,74,76,79,81,84,86,88,
    91,93,95,97,99,101,103,105,106,108,110,111,113,114,116,117,
    118,120,121,122,122,123,124,125,126,126,127,127,127,128,128,128,128
  };
  int v = q[(a & 64) ? 64 - (a & 63) : a & 63];
  return (a & 128) ? -v : v;
}

static void dot(int x, int y) {
  if ((unsigned)x < 128 && (unsigned)y < 64)
    fb[y >> 3][x] |= 1u << (y & 7);
}

static void line(int x, int y, int u, int v) {
  int sx = x < u ? 1 : -1, sy = y < v ? 1 : -1;
  int dx = (u - x) * sx, dy = (y - v) * sy, err = dx + dy;
  for (;;) {
    dot(x, y);
    if (x == u && y == v) break;
    int e = 2 * err;
    if (e >= dy) { err += dy; x += sx; }
    if (e <= dx) { err += dx; y += sy; }
  }
}

// Small column font; only the glyphs used by the demo.
static void text(int x, int y, int scale, const char *s) {
  static const char keys[] = "0123456789SUROVEZMHLFTPKN+ ";
  static const uint8_t glyph[][5] = {
    {62,81,73,69,62},{0,66,127,64,0},{66,97,81,73,70},{33,65,69,75,49},
    {24,20,18,127,16},{39,69,69,69,57},{60,74,73,73,48},{1,113,9,5,3},
    {54,73,73,73,54},{6,73,73,41,30},{38,73,73,73,50},{63,64,64,64,63},
    {127,9,25,41,70},{62,65,65,65,62},{31,32,64,32,31},{127,73,73,73,65},
    {97,81,73,69,67},{127,2,12,2,127},{127,8,8,8,127},{127,64,64,64,64},
    {127,9,9,9,1},{1,1,127,1,1},{127,9,9,9,6},{127,8,20,34,65},
    {127,2,4,8,127},{8,8,62,8,8},{0}
  };
  while (*s) {
    unsigned i = 0;
    while (keys[i] && keys[i] != *s) i++;
    if (keys[i])
      for (int a = 0; a < 5; a++)
        for (int b = 0; b < 7; b++)
          if (glyph[i][a] & (1 << b))
            for (int j = 0; j < scale; j++)
              for (int k = 0; k < scale; k++)
                dot(x + a * scale + j, y + b * scale + k);
    x += 6 * scale;
    s++;
  }
}

static void stars(int t) {
  unsigned seed = 73;
  for (int i = 0; i < 100; i++) {
    seed = seed * 1664525u + 1013904223u;
    int d = (seed + 3 * t) & 127;
    int x = (int)((seed >> 16) & 255) - 128;
    int y = (int)(seed >> 24) - 128;
    dot(64 + ((x * d * d) >> 14), 32 + ((y * d * d) >> 15));
  }
}

static void orbit(int t) {
  stars(t);
  int s = wave(t), c = wave(t + 64), a = wave(2*t), b = wave(2*t+64);
  int px[16], py[16];
  for (int i = 0; i < 16; i++) {
    int r = i < 8 ? 17 : 8;
    int x = i & 1 ? r : -r, y = i & 2 ? r : -r, z = i & 4 ? r : -r;
    int u = (x*c - z*s) >> 7, v = (x*s + z*c) >> 7;
    int depth = 96 + ((v*b + y*a) >> 7);
    px[i] = 64 + u * 96 / depth;
    py[i] = 32 + ((y*b - v*a) * 3 / 4) / depth;
    for (int bit = 1; bit <= 8; bit *= 2)
      if (i & bit) line(px[i], py[i], px[i-bit], py[i-bit]);
  }
}

// A trefoil projected through two rotating axes. Each cross section is a ring.
static void knot(int t) {
  int s = wave(t), c = wave(t + 64);
  for (int i = 0; i < 256; i += 2) {
    int r = 30 + (wave(3*i + 64) >> 3);
    int x = (r * wave(2*i + t)) >> 7, y = (r * wave(2*i + t+64)) >> 7;
    int z = wave(3*i) >> 3;
    int v = (y*c - z*s) >> 8, depth = (y*s + z*c) >> 7;
    int size = 4 + ((depth + 48) >> 4);
    for (int j = 0; j < 256; j += 16) {
      int angle = j + t;
      dot(64+x+((size*wave(angle))>>7),32+v+((size*wave(angle+64))>>8));
    }
  }
}

static void horizon(int t) {
  // Scan the mountains front to back, hiding points below nearer ridges.
  for (int x = 0; x < 128; x += 2) {
    int top = 64;
    for (int z = 0; z < 28; z++) {
      int u = ((x-64)*(z+6)) >> 2, v = 6*z + t;
      int h = wave(u+v) + wave(2*u-v) + wave(u-3*v);
      int y = 61 - z - ((h * (36-z)) >> 9);
      if (y < top) { dot(x,y); top = y; }
    }
    int dx = x-64;
    for (int y = 2; y < top && y < 37; y++) {
      int dy = y-21;
      if (dx*dx + dy*dy < 324 && (y < 15 || y%4))
        { dot(x,y); dot(x+1,y); }
    }
  }
}

int main(void) {
  init();
  uart_puts("SuroV3 RV32E + Zmmul / 25 MHz\r\n");
  unsigned scene = 0, frame = 0, held = 1, fps = 0, count = 0;
  uint32_t epoch = MTIME, sample = epoch;
  for (;;) {
    uint32_t start = MTIME;
    unsigned key = !(GPIO_IN & 2);
    if ((key && !held) || start - epoch >= SOC_CLOCK_HZ * (scene ? 10u : 3u)) {
      scene = (scene + 1) & 3;
      frame = 0;
      epoch = start;
    }
    held = key;
    for (int p = 0; p < 8; p++)
      for (int x = 0; x < 128; x++) fb[p][x] = 0;
    switch (scene) {
      case 0:
        stars(frame);
        for (int p = 1; p < 7; p++)
          for (int x = 6; x < 122; x++) fb[p][x] = 0;
        text(12,11,3,"SUROV3");
        text(23,37,1,"RV32E + ZMMUL");
        text(44,47,1,"25 MHZ");
        break;
      case 1: orbit(frame); break;
      case 2: horizon(frame*2); break;
      case 3: knot(frame); break;
    }
    if (scene) {
      char rate[] = "00 FPS";
      rate[0] += fps / 10;
      rate[1] += fps % 10;
      for (int x = 0; x < 37; x++) fb[0][x] = 0;
      text(0,0,1,rate);
    }
    present();
    if (!scene && !frame) send(0xaf,0);
    frame++;
    count++;
    uint32_t elapsed = MTIME - sample;
    if (elapsed >= SOC_CLOCK_HZ) {
      fps = count * SOC_CLOCK_HZ / elapsed;
      sample += elapsed;
      count = 0;
      uart_puts("scene "); uart_putdec(scene);
      uart_puts(" fps "); uart_putdec(fps); uart_puts("\r\n");
    }
    while (MTIME - start < SOC_CLOCK_HZ / 40) {}
  }
}
