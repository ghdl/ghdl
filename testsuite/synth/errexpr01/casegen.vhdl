entity casegen is
  generic (g : integer := 0);
  port (o : out bit);
end casegen;

architecture rtl of casegen is
begin
  gen : case 10 / g generate
    when 1 =>
      o <= '1';
    when others =>
      o <= '0';
  end generate;
end rtl;
