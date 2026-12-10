library IEEE;
use IEEE.STD_LOGIC_1164.all,
  ieee.numeric_std.all,
  work.Utils_pac.StateNumbers_2_BitsNumbers,
  work.InterModule_formats.arithm_size,
  work.InterModule_formats.reg_size,
  work.InterModule_formats.reg_type,
  work.InterModule_formats.reg_sin_cos_z,
  work.Meta_data_package.meta_data_t;

--! @brief Converts the result into mantissa exponent
--!
--! This is an extra entity of the project
--!   but it is useful for some tests as it reduces the output vector size.
--! It can be used for a pseudo logarithm conversion.
--! It can be used for the VGA Q&D display extra project.\n
--! The latency is 2 as there is a register sync
--!   to detect the exponent and another one to apply it.\n
--! The exponent of this entity is a multiple of the arithm_size.
--! It can be used directly in case of an arithmetic size equal to 1.\n
--! For other values, a simple switch can be the solution,
--!   or there is a need to apply an algorithm to compute the fine value.
--! In such case, the arithmetic size should be lower than
--!   the number of clock cycles between 2 register sync.\n
--! The outputs mantissa, exponent and meta data (expect its strobe)
--!   are stable regardless new data and strobe are arriving or not.\n
--! The mantissa and the exponent are only unstable
--!   between the 2 register sync when the shifts are applying.\n
--! The strobe of the output meta data is updated
--!   to go high after the register sync following the application.
--! It returns to low before the next application.\n
--! Then the output strobe can be used as the newt master clock in the CDC.
--! For the setup and hold time, see in the CNV_coarse entity.

entity MantissaExponent_CNV_coarse is
  generic (
    --! The strobe is set to 1 during the register sync.
    --! At this time, the data registers are no longer shifting.\n
    --! Then the setup time is one master clock cycle.
    --! More delay may be required to run on slower technologies
    --!   or to connect the signals via unbalanced paths.
    strobe_extra_setup_time : natural;
    --! The strobe is reset to 0 during the register sync.
    --! Resetting earlier would have need a counter, as there is no pre reg_sync.\n
    --! If the cycles contains more than 2 register sync,
    --!   the solution is to clear during the previous register sync.
    --! However, this is not planned to be implemented soon as
    --!   the rising edge is oftenly used.\n
    --! Sorry, not yet implemented.
    strobe_hold_time        : integer range 0 to 0 := 0);
  port (
    CLK           : in  std_logic;
    RST           : in  std_logic;
    reg_sync      : in  std_logic;
    meta_data_in  : in  meta_data_t;
    --! Output the meta-data.\n
    --! The strobe is really a data valid and stable.\n
    --! When the strobe goes high, it remains until the data is no longer valid.
    --! In some cases, it can be used as a lower frequency clock.
    meta_data_out : out meta_data_t;
    --! X is taken from the scz\n
    --! Y is voided\n
    --! Z is forwarded as it or voided,
    --!   to be decided if this is handled or another entity is going to do.
    scz_in        : in  reg_sin_cos_z;
    --! The size of the mantissa output can be shorter than the registers.\n
    --! There is a few restrictions.
    --! Please note the highest bit is always 0 is this project,
    --!   as the conversion X,Y to module angle is a non negative and a 0 2.PI.
    mantissa_out  : out std_logic_vector;
    --! The power 2 of the number of bits is the size of the registers plus one
    --!   divided by the arithmetic.\n
    --! The 0 value is taken by an input value equal to a perfect 0.
    --! Even in case the ratio, without the plus one, is a power of 2,
    --!   the high bit is never equal to 1 as the input should always be positive.\n
    --! For more details, see in the code.
    -- exp detect  input  result
    --      0      1xxx   1e4
    --      1      01xx   1e3
    --      2      001x   1e2
    --      3      0001   1e1
    --      4      0000   0e0
    exponent_out  : out std_logic_vector(StateNumbers_2_BitsNumbers(reg_size/arithm_size + 1) - 1 downto 0)
    );

end entity MantissaExponent_CNV_coarse;


architecture arch of MantissaExponent_CNV_coarse is
  signal metadata_during_detection : meta_data_t;
  signal X_D_detect                : reg_type;
  signal exponent_detect           :
    std_logic_vector(StateNumbers_2_BitsNumbers(reg_size/arithm_size + 1 ) - 1 downto 0);
  signal exponent_apply : std_logic_vector(exponent_detect'range);
  constant exponent_stop : std_logic_vector(exponent_detect'range) :=
    std_logic_vector(to_unsigned(reg_size/arithm_size, exponent_apply'length));
  signal bloc_is_zero : std_logic;
  signal strobe_delay : std_logic_vector(strobe_extra_setup_time downto 1);
begin
  assert mantissa_out'length > arithm_size + 1
    report "The length of the mantissa output (" & integer'image(mantissa_out'length) & ")" &
    " should be greater than the arithmetic size plus 1" & integer'image(arithm_size + 1) & ")"
    severity failure;
  assert mantissa_out'length < (reg_size - 1)
    report "The length of the mantissa output (" & integer'image(mantissa_out'length) & ")" &
    " should not be greater than the registers size (" & integer'image(reg_size) & ")"
    severity warning;
  assert false
    report "There are " & integer'image(reg_size - 1 - mantissa_out'length) &
    " exponents values without any precision lost in the mantissa"
    severity note;
  assert strobe_extra_setup_time < reg_size / arithm_size
    report "The extra strobe setup time (" & integer'image(strobe_extra_setup_time) &
    ") should be lower than the register size divided by the arithmetic size (" &
    integer'image(reg_size / arithm_size) & ")"
    severity error;

  detect_proc : process(CLK)
  begin
    CLK_IF : if rising_edge(CLK) then
      REGSYNC_IF : if reg_sync = '1' then
        metadata_during_detection <= meta_data_in;
        bloc_is_zero              <= '0';
        exponent_detect           <= (others => '0');
      elsif metadata_during_detection.strobe = '1' then
        -- Check if they are all zeros.
        -- If so, increment the counter, otherwise clear it.
        if or(scz_in.the_cos(scz_in.the_cos'low + arithm_size - 1 downto scz_in.the_cos'low)) = '0' then
          --! This is OK until 64 bits arithmetic size 1
          --! There are fast carries strategies.
          -- For larger register a shift register may be preferred.
          -- If the strobe is 1, that does not make conflict with the apply process.
          exponent_detect <= std_logic_vector(unsigned(exponent_detect) + 1);
        else
          exponent_detect <= (others => '0');
        end if;
      end if REGSYNC_IF;
      REGSYNC_IF_2 : if reg_sync = '0' then
        -- As usual, shift the registers
        X_D_detect(X_D_detect'high downto X_D_detect'high - arithm_size + 1) <=
          scz_in.the_cos(scz_in.the_cos'low + arithm_size - 1 downto scz_in.the_cos'low);
        X_D_detect(X_D_detect'high - arithm_size downto X_D_detect'low) <=
          X_D_detect(X_D_detect'high downto X_D_detect'low + arithm_size);
      end if REGSYNC_IF_2;
    end if CLK_IF;
  end process detect_proc;

  apply_proc : process(CLK)
    variable md_temp        : meta_data_t;
    variable strobe_delay_v : std_logic_vector(strobe_delay'range);
  begin
    CLK_IF : if rising_edge(CLK) then
      REGSYNC_IF : if reg_sync = '1' then
        if metadata_during_detection.strobe = '1' then
          -- Some new data is arriving.
          -- Clear the strobe. Set the new MD. Set the exponent.
          md_temp                                                           := metadata_during_detection;
          md_temp.strobe                                                    := '0';
          meta_data_out                                                     <= md_temp;
          --! The is a validation to perform here.
          --! The subtract may take some time.
          --! But it is not a problem until the strobe minus the setup time returns to high.
          exponent_out                                                      <=
            std_logic_vector( unsigned ( exponent_stop ) - unsigned( exponent_detect ));
          exponent_apply(exponent_apply'low + exponent_detect'length - 1 downto exponent_apply'low ) <=
            exponent_detect;
        else
          -- No new data is arriving. Set the strobe, now or later
          if strobe_delay'length > 0 then
            strobe_delay_v                      := strobe_delay;
            strobe_delay_v(strobe_delay_v'high) := '1';
            strobe_delay                        <= strobe_delay_v;
          else
            meta_data_out.strobe <= '1';
          end if;
        end if;
      else
        if metadata_during_detection.strobe = '0' and exponent_apply /= exponent_stop then
          -- If the strobe is on, that does not make conflicts with the detect process
          exponent_apply <= std_logic_vector(unsigned(exponent_apply) + 1);
          mantissa_out(mantissa_out'high downto mantissa_out'high - arithm_size + 1) <=
            X_D_detect(X_D_detect'low + arithm_size - 1 downto X_D_detect'low);
          -- Since the length may or may not be a multiple of the arithmetic size
          -- the copy should be made bit to bit.
          for ind in 0 to mantissa_out'length - arithm_size - 1 loop
            mantissa_out(mantissa_out'low + ind) <= mantissa_out(mantissa_out'low + ind + arithm_size);
          end loop;
        end if;
        DELAY_NOT_0 : if strobe_delay'length > 0 then
          strobe_delay_v := strobe_delay;
          if strobe_delay_v(strobe_delay_v 'low) = '1' then
            meta_data_out.strobe <= '1';
          end if;
          strobe_delay_v(strobe_delay_v'high - 1 downto strobe_delay_v'low) :=
            strobe_delay_v(strobe_delay_v'high downto strobe_delay_v'low + 1);
          strobe_delay_v(strobe_delay_v'high) := '0';
          strobe_delay                        <= strobe_delay_v;
        end if DELAY_NOT_0;
      end if REGSYNC_IF;
    end if CLK_IF;
  end process apply_proc;


end architecture arch;
