library ieee;
use ieee.std_logic_1164.all;

entity inout_slice_pad is
  port (pad : inout std_logic;
        i, en : in std_logic;
        o : out std_logic);
end;

architecture behav of inout_slice_pad is
begin
  pad <= i when en = '1' else 'Z';
  o <= pad;
end;

library ieee;
use ieee.std_logic_1164.all;

entity inout_slice is
  port (data : inout std_logic_vector(1 downto 0);
        i, en : in std_logic_vector(1 downto 0);
        o : out std_logic_vector(1 downto 0));
end;

architecture behav of inout_slice is
begin
  gen: for k in 0 to 1 generate
    pad: entity work.inout_slice_pad
      port map (pad => data(k), i => i(k), en => en(k), o => o(k));
  end generate;
end;
