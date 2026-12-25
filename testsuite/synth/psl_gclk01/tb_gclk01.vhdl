library ieee;
use ieee.std_logic_1164.all;

entity tb_gclk01 is
  generic (fail : boolean := false);
end;

architecture behav of tb_gclk01 is
  signal clk : std_logic := '0';
  signal en, a, b : std_logic := '0';
  --  When EN is '0', the values must be ignored.
  constant v_en : std_logic_vector := "0101001010100101";
  constant v_a  : std_logic_vector := "1111110011010000";
  constant v_b  : std_logic_vector := "1010101111001010";
begin
  dut : entity work.gclk01 port map (clk, en, '1', a, b);

  process
    --  Value of A in the last enabled cycle.
    variable last : std_logic := '0';
  begin
    wait for 1 ns;
    for i in v_en'range loop
      clk <= '1';
      --  Change the inputs just after the edge.
      wait for 0 ns;
      en <= v_en (i);
      if v_en (i) = '1' then
        --  a and b alternate at each enabled cycle.
        a <= not last;
        b <= last;
        last := not last;
        if fail and i > 8 then
          b <= '0';
        end if;
      else
        a <= v_a (i);
        b <= v_b (i);
      end if;
      wait for 1 ns;
      clk <= '0';
      wait for 1 ns;
    end loop;
    wait;
  end process;
end;
