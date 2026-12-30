package forge

import java.lang.foreign.{Arena, FunctionDescriptor, Linker, MemorySegment, SymbolLookup, ValueLayout}
import java.lang.invoke.{MethodHandle, MethodHandles, MethodType}

/** JavaFX on macOS does not say whether its buttons, check boxes and radio buttons are enabled, so macOS takes every
  * one of them for disabled: screen readers and automation then pass them by. The answer is added here to the JavaFX
  * class that those elements come from. It asks JavaFX the same question that it answers for menus, so a disabled
  * button stays disabled.
  */
object MacAccessibility:
  private val pointer = ValueLayout.ADDRESS
  private lazy val linker = Linker.nativeLinker()
  private lazy val runtime = SymbolLookup.libraryLookup("/usr/lib/libobjc.A.dylib", Arena.global())

  private def function(name: String, result: ValueLayout, arguments: ValueLayout*): MethodHandle =
    linker.downcallHandle(runtime.find(name).orElseThrow(), FunctionDescriptor.of(result, arguments*))
  private def call[A](handle: MethodHandle, arguments: Any*): A =
    handle.invokeWithArguments(arguments.map(_.asInstanceOf[Object])*).asInstanceOf[A]
  private def text(value: String): MemorySegment = Arena.global().allocateFrom(value)

  private lazy val selector = function("sel_registerName", pointer, pointer)
  private lazy val findClass = function("objc_getClass", pointer, pointer)
  private lazy val findMethod = function("class_getInstanceMethod", pointer, pointer, pointer)
  private lazy val addMethod = function("class_addMethod", ValueLayout.JAVA_BOOLEAN, pointer, pointer, pointer, pointer)
  private lazy val ask = function("objc_msgSend", pointer, pointer, pointer)
  private lazy val askAbout = function("objc_msgSend", pointer, pointer, pointer, pointer)
  private lazy val askYes = function("objc_msgSend", ValueLayout.JAVA_BOOLEAN, pointer, pointer)

  private def named(name: String): MemorySegment = call(selector, text(name))

  private lazy val request = named("requestNodeAttribute:")
  private lazy val truth = named("boolValue")
  private lazy val attribute: MemorySegment =
    val name: MemorySegment = call(ask, call[MemorySegment](findClass, text("NSString")), named("alloc"))
    call(askAbout, name, named("initWithUTF8String:"), text("AXEnabled"))

  /** Called by macOS for one element. An error here would end the program, so it answers "enabled" instead. */
  @scala.annotation.nowarn("id=E235")
  def enabled(element: MemorySegment, command: MemorySegment): Boolean =
    try
      val answer: MemorySegment = call(askAbout, element, request, attribute)
      answer.address == 0 || call[java.lang.Boolean](askYes, answer, truth)
    catch case _: Throwable => true

  private var added = false

  /** To be called on the thread of the window, after JavaFX has started. False when there was nothing to add. */
  def install(): Boolean =
    if !added then added = add()
    added

  private def add(): Boolean =
    System.getProperty("os.name", "").startsWith("Mac") && {
      val elements: MemorySegment = call(findClass, text("AccessibleBase"))
      val system: MemorySegment = call(findClass, text("NSAccessibilityElement"))
      val question = named("isAccessibilityEnabled")
      // A JavaFX that answers itself is left alone.
      elements.address != 0 &&
      call[MemorySegment](findMethod, elements, question) == call[MemorySegment](findMethod, system, question) && {
        val handle = MethodHandles.lookup().findVirtual(
          getClass,
          "enabled",
          MethodType.methodType(java.lang.Boolean.TYPE, classOf[MemorySegment], classOf[MemorySegment])
        ).bindTo(this)
        val answer =
          linker.upcallStub(handle, FunctionDescriptor.of(ValueLayout.JAVA_BOOLEAN, pointer, pointer), Arena.global())
        call[java.lang.Boolean](addMethod, elements, question, answer, text("B16@0:8"))
      }
    }
