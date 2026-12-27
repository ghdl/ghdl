entity e3 is port (a : in bit; o : out bit); end;
architecture x of e3 is

begin
process variable v : bit; begin loop v := not v; end loop; end process;
end;
