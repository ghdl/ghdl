use work.pkg.all;

entity dispint01 is
  port (x : in x_coord;
        speed : in speed_t;
        flip_x : out x_coord;
        half : out small_x;
        low : out x_coord range 0 to 7;
        back : out speed_t);
end entity;

architecture rtl of dispint01 is
begin
  flip_x <= x_coord (639 - integer (x));
  half <= small_x (integer (x) mod 101);
  low <= x mod 8;
  back <= speed_t (-integer (speed));
end architecture;
