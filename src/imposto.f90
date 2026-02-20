module imposto_mod
  implicit none
  private

  public :: calcular_ir_anual

contains

  pure function calcular_ir_anual(renda_anual) result(imposto_total)
    real(8), intent(in) :: renda_anual
    real(8) :: imposto_total
    real(8) :: base_restante
    real(8) :: limite_inferior
    real(8) :: limite_superior
    real(8) :: valor_faixa
    integer :: i

    ! Faixas anuais de exemplo para cálculo progressivo.
    real(8), parameter :: faixas(4) = [24000.0d0, 36000.0d0, 60000.0d0, 120000.0d0]
    real(8), parameter :: aliquotas(5) = [0.0d0, 0.075d0, 0.15d0, 0.225d0, 0.275d0]

    imposto_total = 0.0d0
    base_restante = max(0.0d0, renda_anual)
    limite_inferior = 0.0d0

    do i = 1, size(faixas)
      limite_superior = faixas(i)
      valor_faixa = min(base_restante, limite_superior - limite_inferior)

      if (valor_faixa <= 0.0d0) exit

      imposto_total = imposto_total + valor_faixa * aliquotas(i)
      base_restante = base_restante - valor_faixa
      limite_inferior = limite_superior
    end do

    if (base_restante > 0.0d0) then
      imposto_total = imposto_total + base_restante * aliquotas(size(aliquotas))
    end if
  end function calcular_ir_anual

end module imposto_mod
