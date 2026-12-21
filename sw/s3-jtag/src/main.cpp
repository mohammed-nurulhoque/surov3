// ESP32-S3 native USB Serial/JTAG peripheral, GPIO matrix bridge mode.
// See https://github.com/emard/esp32s3-jtag for the hardware routing technique.
#include <Arduino.h>
#include <driver/usb_serial_jtag.h>
#include <esp_rom_gpio.h>
#include <soc/gpio_sig_map.h>
#include <soc/usb_serial_jtag_reg.h>

constexpr int tck = 13, tms = 12, tdi = 11, tdo = 10;

void setup() {
  pinMode(tdo, INPUT);
  Serial.begin();
  // Listen only: KEY+ is a button, not a UART input on the OLED bitstream.
  Serial1.begin(115200, SERIAL_8N1, 44, -1);
}

void loop() {
  static bool routed = false;
  const bool connected = usb_serial_jtag_is_connected();
  if (connected != routed) {
    if (connected) {
      esp_rom_gpio_connect_in_signal(tdo, USB_JTAG_TDO_BRIDGE_IDX, false);
      REG_SET_BIT(USB_SERIAL_JTAG_CONF0_REG, USB_SERIAL_JTAG_USB_JTAG_BRIDGE_EN);
      for (int pin : {tms, tdi, tck}) pinMode(pin, OUTPUT);
      esp_rom_gpio_connect_out_signal(tms, USB_JTAG_TMS_IDX, false, false);
      esp_rom_gpio_connect_out_signal(tdi, USB_JTAG_TDI_IDX, false, false);
      esp_rom_gpio_connect_out_signal(tck, USB_JTAG_TCK_IDX, false, false);
    } else {
      for (int pin : {tck, tms, tdi}) pinMode(pin, INPUT);
      REG_CLR_BIT(USB_SERIAL_JTAG_CONF0_REG, USB_SERIAL_JTAG_USB_JTAG_BRIDGE_EN);
    }
    routed = connected;
  }
  while (Serial1.available() && Serial.availableForWrite()) Serial.write(Serial1.read());
  delay(1);
}
