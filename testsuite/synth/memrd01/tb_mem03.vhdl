library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity tb_mem03 is
end tb_mem03;

architecture behav of tb_mem03 is
  signal clk, rst, en, we : std_logic := '0';
  signal waddr, raddr : unsigned (2 downto 0) := "000";
  signal din, o1, o2, o3 : std_logic_vector (7 downto 0) := x"00";
begin
  dut : entity work.mem03
    port map (clk => clk, rst => rst, en => en, we => we,
              waddr => waddr, raddr => raddr, din => din,
              o1 => o1, o2 => o2, o3 => o3);

  process
    type mem_t is array (0 to 7) of std_logic_vector (7 downto 0);
    variable m1, m2, m3 : mem_t := (others => x"00");
    variable e1, e2, e3 : std_logic_vector (7 downto 0) := x"00";
    variable seed : unsigned (15 downto 0) := x"ace1";
    variable wa, ra : natural range 0 to 7;
  begin
    for i in 0 to 499 loop
      --  Pseudo random inputs (LFSR).
      for j in 1 to 16 loop
        seed := seed (14 downto 0)
          & (seed (15) xor seed (13) xor seed (12) xor seed (10));
      end loop;
      rst <= seed (15) and seed (14) and seed (13);
      en <= seed (0);
      we <= seed (1);
      waddr <= seed (4 downto 2);
      if seed (12) = '1' then
        raddr <= seed (4 downto 2);
      else
        raddr <= seed (7 downto 5);
      end if;
      din <= std_logic_vector (seed (12 downto 5));
      if i = 0 then
        --  To initialize the outputs.
        rst <= '1';
        en <= '1';
      end if;
      wait for 1 ns;

      --  Compute the expected result.
      wa := to_integer (waddr);
      ra := to_integer (raddr);
      m1 (wa) := din;
      e1 := not m1 (ra);
      if we = '1' then
        m2 (wa) := din;
        m3 (wa)(3 downto 0) := din (3 downto 0);
      end if;
      if en = '1' then
        m2 (2) := not din;
        m3 (wa)(7 downto 4) := din (7 downto 4);
      end if;
      e2 := std_logic_vector (unsigned (m2 (ra)) + 1);
      e3 := not m3 (ra);

      clk <= '1';
      wait for 1 ns;
      clk <= '0';
      wait for 1 ns;
      assert o1 = e1 report "o1" severity failure;
      assert o2 = e2 report "o2" severity failure;
      assert o3 = e3 report "o3" severity failure;
    end loop;
    wait;
  end process;
end behav;
