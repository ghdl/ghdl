entity resol_arr01 is end;
architecture a of resol_arr01 is
  type u is ('U', '0', '1');
  type uv is array (natural range <>) of u;
  type uvv is array (natural range <>) of uv (0 to 2);
  function rf (v : uvv) return uv is
    variable r : uv (0 to 2) := (others => 'U');
  begin
    for i in v'range loop
      for j in r'range loop
        if v (i)(j) /= 'U' then r (j) := v (i)(j); end if;
      end loop;
    end loop;
    return r;
  end;
  subtype rv is rf uv;
  subtype rv3 is rv (0 to 2);
  signal s : rv (0 to 2);
  signal s3 : rv3;
begin
  s <= "0UU";
  s3 <= "0UU";
  s3 <= "U1U";
  s <= "U1U";
  process begin
    wait for 1 ns;
    assert s3 = "01U" severity failure;
    assert s = "01U" severity failure;
    report "ok"; wait;
  end process;
end;
