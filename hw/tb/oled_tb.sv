// Run from the OLED bitstream directory with Verilator (see docs/colorlight-oled.md).
`timescale 1ns/1ps
module oled_tb;
  bit clk25, uart_rx = 1;
  wire uart_tx, oled_clk, oled_din, oled_cs_n, oled_dc, oled_rst_n;
  SuroColorlight dut(.*);
  always #20 clk25 = ~clk25;
  initial #4s $fatal(1, "OLED timeout");

  int bits, frames, page, col, commands, changes;
  bit [7:0] value, pixels[0:1023];
  bit enabled;
  int fd;
  initial fd = $fopen("frames.bin", "wb");
  always @(posedge oled_clk) begin
    if (oled_cs_n || !oled_rst_n) $fatal(1, "clock outside SPI transaction");
    value = {value[6:0], oled_din};
    bits++;
  end
  always @(posedge oled_cs_n) if (oled_rst_n) begin
    if (bits != 8) $fatal(1, "bad byte length %d", bits);
    bits = 0;
    if (!oled_dc) begin
      if (value == 'haf) enabled = 1;
      if (value == (8'hb0 + page[7:0])) commands = 1;
      else if (commands == 1 && value == 0) commands = 2;
      else if (commands == 2 && value == 'h10) commands = 3;
      else commands = 0;
    end else begin
      if (commands != 3) $fatal(1, "bad page address");
      if (value != pixels[128*page+col]) changes++;
      pixels[128*page+col] = value;
      $fwrite(fd, "%c", value);
      col++;
      if (col == 128) begin
        commands = 0;
        col = 0;
        page++;
        if (page == 8) begin
          if (changes == 0 || (frames != 0 && !enabled)) $fatal(1, "repeated or disabled frame");
          if (frames % 10 == 0) $display("frame %0d at %0t: %0d changed bytes", frames, $time, changes);
          changes = 0;
          page = 0;
          frames++;
          // Allow a full FPS sample, then step through all three animations.
          uart_rx = !(frames == 44 || frames == 60 || frames == 76);
          if (frames == 92) begin
            $fclose(fd);
            $finish;
          end
        end
      end
    end
  end
endmodule
