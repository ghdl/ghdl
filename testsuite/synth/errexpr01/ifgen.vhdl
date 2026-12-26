entity ifgen is
  generic (g : integer := 0);
  port (o : out bit);
end ifgen;

architecture rtl of ifgen is
begin
  gen : if 10 / g = 1 generate
    o <= '1';
  end generate;
end rtl;
