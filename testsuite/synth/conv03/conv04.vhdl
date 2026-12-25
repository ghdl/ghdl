use work.pkg_conv03.all;

entity conv04 is
  port (in_mat : in nat_mat_t;
        out_mat : out nat_mat_t;
        in_bool : in barr_t;
        out_bool : out barr_t;
        in_carr : in carr_t;
        out_carr : out carr_t;
        in_neg : in neg_t;
        out_neg : out neg_t;
        in_col : in col_t;
        out_col : out col_t;
        in_anon : in color_t range green to blue;
        out_anon : out color_t range green to blue;
        in_zero : in zero_t;
        out_zero : out zero_t;
        in_sfix : in sfix_arr_t;
        out_sfix : out sfix_arr_t;
        in_br : in bit_rec_arr_t;
        out_br : out bit_rec_arr_t);
end conv04;

architecture behav of conv04 is
begin
  out_mat <= in_mat;
  out_bool <= in_bool;
  out_carr <= in_carr;
  out_neg <= in_neg;
  out_col <= in_col;
  out_anon <= in_anon;
  out_zero <= in_zero;
  out_sfix <= in_sfix;
  out_br <= in_br;
end behav;
