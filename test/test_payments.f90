!> interface, implements, sealed y match, compilados y ejecutados.
program test_payments
  use, intrinsic :: iso_fortran_env, only: real64
  use checks, only: check, check_text, finish
  use payments, only: card_t, cash_t, order_t, pay
  use tendroforge_error, only: error_t
  implicit none

  call run()
  call finish()

contains

  subroutine run()
    type(order_t) :: order
    type(error_t), allocatable :: error
    character(len=:), allocatable :: receipt

    allocate (order%payment, source=card_t(number='42'))
    call pay(order, 500.0_real64, receipt, error)
    call check('la tarjeta cobra', .not. allocated(error))
    call check_text('el procedimiento y el match son los de la tarjeta', receipt, 'cobrado (tarjeta 42)')
    call check('una funcion del contrato', order%payment%installments() == 3)
    call pay(order, 5000.0_real64, receipt, error)
    call check('el error del contrato vuelve', allocated(error))

    deallocate (order%payment)
    allocate (order%payment, source=cash_t(received=100))
    call pay(order, 60.0_real64, receipt, error)
    call check_text('el mismo pedido, con otro medio', receipt, 'recibido (efectivo)')
    call pay(order, 60.0_real64, receipt, error)
    call check('self conserva lo que cambio', allocated(error))
  end subroutine run

end program test_payments
