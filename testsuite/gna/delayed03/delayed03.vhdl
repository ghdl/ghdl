package delayed03_p is
  function inv (b : bit) return bit;
end;
package body delayed03_p is
  function inv (b : bit) return bit is begin return not b; end;
end;
use work.delayed03_p.all;
entity delayed03_sub is port (p, i : in bit; v : bit_vector (0 to 1)); end;
architecture a of delayed03_sub is
  signal n : natural := 0;
begin
  process begin
    assert p = '1' and p'delayed = '1' and p'delayed (1 ns) = '1' and p'last_value = '1' severity failure;
    assert i = '1' and i'delayed = '1' and i'delayed (1 ns) = '1' and i'last_value = '1' severity failure;
    assert v = "11" and v'delayed = "11" and v'delayed (1 ns) = "11" and v'last_value = "11" severity failure;
    wait for 5 ns;
    assert p'delayed = '1' and p'delayed (1 ns) = '1' and p'delayed'stable (4 ns) and i'delayed'stable and i'delayed'quiet (4 ns) severity failure;
    report "done";
    wait;
  end process;
  process (p'delayed, i'delayed (1 ns), v'delayed) begin
    assert now = 0 ns severity failure;
  end process;
end;
use work.delayed03_p.all;
entity delayed03 is end;
architecture a of delayed03 is signal s : bit := '1'; signal z : bit := '0'; signal v : bit_vector (0 to 1) := "11"; begin
  dut : entity work.delayed03_sub port map (p => s, i => inv (z), v => v);
end;
