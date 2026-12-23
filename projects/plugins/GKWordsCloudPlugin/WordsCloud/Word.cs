/*
 *  "Word Cloud (Tag Cloud)".
 *  Copyright (C) 2011 by George Mamaladze.
 *  http://sourcecodecloud.codeplex.com/
 *  https://www.codeproject.com/Articles/224231/Word-Cloud-Tag-Cloud-Generator-Control-for-NET-Win
 *
 *  This licensed under The Code Project Open License (CPOL).
 *
 *  Adapted for the GEDKeeper project by Sergey V. Zhdanovskih in September 2017.
 */

using System;

namespace GKWordsCloudPlugin.WordsCloud
{
    /// <summary>
    ///   A text item of the word cloud: caption with the number of occurrences (weight).
    /// </summary>
    public class Word
    {
        public const float MaxFontSize = 40;
        public const float MinFontSize = 6;


        public readonly string Text;
        public readonly int Occurrences;

        public Word(string text, int occurrences)
        {
            Text = text;
            Occurrences = occurrences;
        }
    }
}
