entity reg is port (i : in bit; o : out bit); end;
architecture a of reg is begin o <= not i; end;
entity h is port (i : in bit; o : out bit); end;
architecture a of h is signal t : bit; begin
  wire : entity work.reg port map (i, t);
  module : entity work.reg port map (t, o);
end;
