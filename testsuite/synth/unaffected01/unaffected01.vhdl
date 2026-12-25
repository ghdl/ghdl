library ieee; use ieee.std_logic_1164.all;
entity unaffected01 is
  port (clk, en : std_logic; s : std_logic_vector (1 downto 0); a, b : std_logic_vector (3 downto 0);
        q1, q2, q3, q4 : out std_logic_vector (3 downto 0));
end;
architecture behav of unaffected01 is
begin
  --  Selected assignment in a process.
  process (clk) begin
    if rising_edge (clk) then
      with s select q1 <= a when "00", b when "01", unaffected when others;
    end if;
  end process;
  --  After another assignment.
  process (all) begin
    q2 <= not a;
    with s select q2 <= a when "00", unaffected when "01" | "10", b when others;
  end process;
  --  Of a slice, conditional.
  process (clk) begin
    if rising_edge (clk) then
      q3 <= a;
      q3 (2 downto 1) <= b (1 downto 0) when en = '1' else unaffected when s = "00" else "11";
    end if;
  end process;
  process (clk) begin
    if rising_edge (clk) then
      q4 <= unaffected when en = '0' else a xor b;
    end if;
  end process;
end;
