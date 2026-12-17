library ieee;
use ieee.std_logic_1164.all;

entity tb_inout_slice is
end;

architecture behav of tb_inout_slice is
  signal data, i, en, o : std_logic_vector(1 downto 0);
begin
  dut: entity work.inout_slice
    port map (data => data, i => i, en => en, o => o);

  process
  begin
    --  The pads drive the bus.
    data <= "ZZ";
    i <= "10";
    en <= "11";
    wait for 1 ns;
    assert data = "10" severity failure;
    assert o = "10" severity failure;

    --  The bus drives the pads.
    en <= "00";
    data <= "01";
    wait for 1 ns;
    assert o = "01" severity failure;

    --  One pad drives, the other reads.
    en <= "10";
    i <= "11";
    data <= "Z0";
    wait for 1 ns;
    assert data = "10" severity failure;
    assert o = "10" severity failure;
    wait;
  end process;
end;
