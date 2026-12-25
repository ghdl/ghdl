entity abs01 is
  port (a, b : in integer range 0 to 639;
        s : in integer range -128 to 127;
        dist : out integer range 0 to 639;
        mag : out integer range 0 to 128;
        level : out integer range 0 to 255);
end entity;

architecture rtl of abs01 is
  --  No negative values: the net is unsigned, and abs must not use the MSB as
  --  a sign.
  type level_t is range 0 to 255;
begin
  dist <= abs (a - b);
  mag <= abs s;
  level <= integer (abs level_t (a mod 256));
end architecture;
