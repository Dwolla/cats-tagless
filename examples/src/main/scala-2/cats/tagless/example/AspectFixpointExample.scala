/*
 * Copyright 2019 cats-tagless maintainers
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package cats.tagless.example

import cats.syntax.all.*
import cats.*
import cats.data.*
import cats.effect.*
import cats.tagless.aop.*
import cats.tagless.Derive

object AspectFixpointExample extends IOApp.Simple {
  override def run: IO[Unit] =
    buildMyAlg[IO].callsFoo.run
      .map(_.leftMap(_.mkString(", ")))
      .flatMap(IO.println) // prints (MyAlg.callsFoo, MyAlg.foo,43)

  def buildMyAlg[F[_]: Monad] =
    AspectFixpoint.instrument(
      constructor = MyAlg[WriterT[F, List[String], *]],
      transformation = new WriteInstrumentation
    )
}

trait MyAlg[F[_]] {
  def foo: F[Int]
  def callsFoo: F[Int]
}

object MyAlg {
  def apply[F[_]: Monad]: Eval[MyAlg[F]] => MyAlg[F] = new MyAlgImpl(_)

  implicit val instrument: Instrument[MyAlg] = Derive.instrument

  private class MyAlgImpl[F[_]: Monad](self: Eval[MyAlg[F]]) extends MyAlg[F] {
    def foo: F[Int] = 42.pure[F]
    def callsFoo: F[Int] = self.value.foo.map(_ + 1)
  }
}

class WriteInstrumentation[F[_]: Monad]
    extends (Instrumentation[WriterT[F, List[String], *], *] ~> WriterT[F, List[String], *]) {
  override def apply[A](fa: Instrumentation[WriterT[F, List[String], *], A]): WriterT[F, List[String], A] =
    WriterT.tell(List(s"${fa.algebraName}.${fa.methodName}")) >> fa.value
}
