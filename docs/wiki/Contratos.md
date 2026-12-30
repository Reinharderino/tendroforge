Interfaces, tipos sellados y casos exhaustivos. Como en TypeScript, se comprueban al traducir y no cuestan nada en ejecución.

```f90f
module pagos
  use, intrinsic :: iso_fortran_env, only: real64
  implicit none

  type, interface, sealed :: pago_t            ! qué debe saber hacer
    subroutine cobrar(monto)
      real(real64), intent(in) :: monto
    end subroutine cobrar
  end type pago_t

  type, implements(pago_t) :: tarjeta_t        ! promete hacerlo
    character(len=:), allocatable :: numero
  contains
    procedure, sealed :: cobrar => cobrar_tarjeta
  end type tarjeta_t

  type, implements(pago_t) :: efectivo_t
    real(real64) :: recibido = 0
  contains
    procedure :: cobrar => cobrar_efectivo
  end type efectivo_t

contains

  function describir(pago) result(texto)
    class(pago_t), intent(in) :: pago
    character(len=:), allocatable :: texto
    match (pago)                               ! deben estar todos
      type is (tarjeta_t)
        texto = 'tarjeta '//pago%numero
      type is (efectivo_t)
        texto = 'efectivo'
    end match
  end function describir

  subroutine cobrar_tarjeta(self, monto)
    class(tarjeta_t), intent(inout) :: self
    real(real64), intent(in) :: monto
    print *, 'cobrando', monto, 'a', self%numero
  end subroutine cobrar_tarjeta

  subroutine cobrar_efectivo(self, monto)
    class(efectivo_t), intent(inout) :: self
    real(real64), intent(in) :: monto
    self%recibido = self%recibido + monto
  end subroutine cobrar_efectivo
end module pagos
```

| Si | `forge build` dice |
|---|---|
| A un tipo le falta un procedimiento | `tarjeta_t no cumple pago_t: falta cobrar(monto)` |
| Otro módulo extiende un tipo sellado | `efectivo_t es sealed: solo se puede extender en su módulo, pagos` |
| Agregas un medio de pago y olvidas un `match` | `match no cubre todos los casos de pago_t: falta cheque_t` |

## Diferencias con TypeScript

- Un tipo puede cumplir varias interfaces, pero solo la primera se puede usar como `class(pago_t)`: Fortran tiene herencia simple.
- Las interfaces llevan procedimientos, no campos.
- Corre `forge build` desde la raíz del proyecto: solo ve lo que está bajo esa ruta.

Más detalle: [contratos y tipos sellados](https://github.com/Reinharderino/tendroforge/blob/main/docs/GLOSARIO.md#contratos-y-tipos-sellados).
