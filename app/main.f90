program main
  use imposto_mod, only : calcular_ir_anual
  implicit none

  real(8) :: renda_anual
  real(8) :: imposto
  real(8) :: aliquota_efetiva

  print *, "Informe sua renda anual (R$):"
  read(*,*) renda_anual

  imposto = calcular_ir_anual(renda_anual)

  if (renda_anual > 0.0d0) then
    aliquota_efetiva = (imposto / renda_anual) * 100.0d0
  else
    aliquota_efetiva = 0.0d0
  end if

  print '(A,F12.2)', "Imposto estimado (R$): ", imposto
  print '(A,F10.2,A)', "Aliquota efetiva (%): ", aliquota_efetiva, "%"
end program main
