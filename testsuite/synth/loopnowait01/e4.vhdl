entity e4 is port (a : in bit; o : out bit); end;
architecture x of e4 is

begin
process begin while a = '0' loop null; end loop; wait; end process;
end;
