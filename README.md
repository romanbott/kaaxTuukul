# kaaxTuukul
_Árbol de ideas_ o _árbol abstracto_ en maya.

## Detalles de la implementación

### **Árboles generales (no binarios) y genéricos sobre un tipo `'a`**

El constructor `Node` tiene la firma `Node a [Tree a]`.

* **`a`:** El primer argumento, `a`, hace que el árbol sea **genérico**. La variable de tipo `a` puede ser instanciada con cualquier tipo (`Int`, `String`, otro tipo de dato, etc.), lo que permite que el árbol almacene cualquier tipo de valor sin reescribir la definición del tipo.
* **`[Tree a]`:** El segundo argumento es una **lista de `Tree a`**. Gracias e esto es que podemos construir árboles con un número variable de hijos.
    * **Flexibilidad:** A diferencia de un árbol binario fijo (que solo permite 2 hijos), el uso de una lista de hijos permite que un nodo tenga **cero, uno o cualquier número de hijos**.
    * **Representación implícita de nodos sin hijos:** La lista vacía `[]` representa el caso de un nodo que no tiene hijos, es decir, un **nodo hoja** o *terminal*.
    Esto simplifica la estructura del nodo ya que no necesita un constructor de tipo separado para las hojas si el árbol no está vacío.

### **Tipo de datos recursivo**

La definición de `Tree a` es un **Tipo de Dato Algebraico (ADT) recursivo**.

* El tipo se define en términos de sí mismo (`Tree a` aparece dentro de su propia definición: `[Tree a]`).
* Esta recursión es esencial para modelar estructuras de datos que son inherentemente recursivas, como los árboles. 
* **Término de la recursión:** La recursión termina de forma natural en un nodo hoja, donde el segundo elemento es la lista vacía `[]`.


## Integrantes

+ Román Ismael Contreras Morales
    - No. de Cuenta: 306049851
