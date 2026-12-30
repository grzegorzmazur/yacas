package net.sf.yacas;

import java.io.Writer;

/**
 * Another current output, until it is closed. Each output has its own last
 * printed character: the first token of a new one needs no space before it,
 * whatever has been printed elsewhere.
 */
class LispLocalOutput implements AutoCloseable
{
  LispLocalOutput(LispEnvironment aEnvironment, Writer aOutput)
  {
    iEnvironment = aEnvironment;
    iPreviousOutput = aEnvironment.iCurrentOutput;
    iPreviousLastChar = aEnvironment.iCurrentPrinter.LastChar();

    if (iPreviousOutput == aEnvironment.iInitialOutput)
      aEnvironment.iInitialOutputLastChar = iPreviousLastChar;

    aEnvironment.iCurrentOutput = aOutput;

    // ToStdout() in ToString() goes on where the initial output has stopped
    aEnvironment.iCurrentPrinter.RememberLastChar(
        aOutput == aEnvironment.iInitialOutput ? aEnvironment.iInitialOutputLastChar : 0);
  }

  @Override
  public void close()
  {
    if (iEnvironment.iCurrentOutput == iEnvironment.iInitialOutput)
      iEnvironment.iInitialOutputLastChar = iEnvironment.iCurrentPrinter.LastChar();

    iEnvironment.iCurrentOutput = iPreviousOutput;

    iEnvironment.iCurrentPrinter.RememberLastChar(
        iPreviousOutput == iEnvironment.iInitialOutput ? iEnvironment.iInitialOutputLastChar
                                                       : iPreviousLastChar);
  }

  private final LispEnvironment iEnvironment;
  private final Writer iPreviousOutput;
  private final char iPreviousLastChar;
}
