entity exp01 is
  port (a : in integer range 0 to 639;
        s : in integer range -7 to 7;
        p0 : out integer;
        p1 : out integer;
        p2 : out integer;
        p3 : out integer;
        p5 : out integer;
        near : out boolean);
end entity;

architecture rtl of exp01 is
begin
  p0 <= s ** 0;
  p1 <= s ** 1;
  p2 <= a ** 2;
  p3 <= s ** 3;
  p5 <= s ** 5;
  near <= (a - 80) ** 2 + (s - 3) ** 2 <= 1600;
end architecture;
