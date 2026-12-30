! GENERADO por forge build desde payments.f90f. No editar: cambia el .f90f.
# 1 "payments.f90f"
!> Medios de pago: un contrato sellado, otro que solo se comprueba, y match sobre los dos medios que hay.
module payments
  use, intrinsic :: iso_fortran_env, only: real64
  use tendroforge_error, only: error_t, fail
  implicit none
  private
  public :: payment_t, card_t, cash_t, order_t, describe, pay

  !> Lo que se le pide a un medio de pago.
# 13 "payments.f90"
  type, abstract :: payment_t
  contains
    procedure(payment_t_charge), deferred :: charge
    procedure(payment_t_installments), deferred :: installments
  end type payment_t
  abstract interface
    !> Cobra, o explica por qué no.
    subroutine payment_t_charge(self, amount, receipt, error)
      import
      class(payment_t), intent(inout) :: self
      real(real64), intent(in) :: amount
      character(len=:), allocatable, intent(out) :: receipt
      type(error_t), allocatable, intent(out) :: error
    end subroutine

    integer function payment_t_installments(self)
      import
      class(payment_t), intent(in) :: self
    end function
  end interface
# 21 "payments.f90f"

# 36 "payments.f90"
  type, abstract :: named_t
  contains
    procedure(named_t_label), deferred :: label
  end type named_t
  abstract interface
    pure function named_t_label(self) result(text)
      import
      class(named_t), intent(in) :: self
      character(len=:), allocatable :: text
    end function
  end interface
# 27 "payments.f90f"

  !> Con dos contratos: payment_t se puede usar como class(payment_t); named_t solo se comprueba.
  type, extends(payment_t) :: card_t
# 30 "payments.f90f"
    character(len=:), allocatable :: number
  contains
    procedure, non_overridable :: charge => charge_card
# 33 "payments.f90f"
    procedure :: installments => card_installments
    procedure :: label => card_label
  end type card_t

  type, extends(payment_t) :: cash_t
# 38 "payments.f90f"
    real(real64) :: received = 0
  contains
    procedure :: charge => charge_cash
    procedure :: installments => cash_installments
  end type cash_t

  type :: order_t
    class(payment_t), allocatable :: payment
  end type order_t

contains

  !> La función queda definida en cada caso: si faltara uno, forge no la traduciría.
  function describe(order) result(text)
    type(order_t), intent(in) :: order
    character(len=:), allocatable :: text
# 54 "payments.f90f"
    select type (payment => order%payment)
# 55 "payments.f90f"
      type is (card_t)
        text = payment%label()
      type is (cash_t)
        text = 'efectivo'
# 59 "payments.f90f"
    class default
      error stop 'match: tipo no previsto'
    end select
# 60 "payments.f90f"
  end function describe

  subroutine pay(order, amount, receipt, error)
    type(order_t), intent(inout) :: order
    real(real64), intent(in) :: amount
    character(len=:), allocatable, intent(out) :: receipt
    type(error_t), allocatable, intent(out) :: error
# 67 "payments.f90f"
    call order%payment%charge(amount, receipt, error=error)
    if (allocated(error)) return
# 68 "payments.f90f"
    receipt = receipt//' ('//describe(order)//')'
  end subroutine pay

  subroutine charge_card(self, amount, receipt, error)
    class(card_t), intent(inout) :: self
    real(real64), intent(in) :: amount
    character(len=:), allocatable, intent(out) :: receipt
    type(error_t), allocatable, intent(out) :: error
    if (amount > 1000) then
      call fail(error, 'payment.limit', 'La tarjeta '//self%number//' no tiene cupo')
      return
    end if
    receipt = 'cobrado'
  end subroutine charge_card

  subroutine charge_cash(self, amount, receipt, error)
    class(cash_t), intent(inout) :: self
    real(real64), intent(in) :: amount
    character(len=:), allocatable, intent(out) :: receipt
    type(error_t), allocatable, intent(out) :: error
    if (self%received < amount) then
      call fail(error, 'payment.short', 'Falta dinero')
      return
    end if
    self%received = self%received - amount
    receipt = 'recibido'
  end subroutine charge_cash

  integer function card_installments(self)
    class(card_t), intent(in) :: self
    card_installments = merge(3, 1, len(self%number) > 0)
  end function card_installments

  integer function cash_installments(self)
    class(cash_t), intent(in) :: self
    cash_installments = merge(1, 0, self%received > 0)
  end function cash_installments

  pure function card_label(self) result(text)
    class(card_t), intent(in) :: self
    character(len=:), allocatable :: text
    text = 'tarjeta '//self%number
  end function card_label

end module payments
