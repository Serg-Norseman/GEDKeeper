/*
 *  GEDKeeper, the personal genealogical database editor.
 *  Copyright (C) 2009-2026 by Sergey V. Zhdanovskih.
 *
 *  Licensed under the GNU General Public License (GPL) v3.
 *  See LICENSE file in the project root for full license information.
 */

using System;
using System.Collections.Generic;
using System.Reflection;
using BSLib;

namespace GKCore.Design
{
    [AttributeUsage(AttributeTargets.Field)]
    public class ControlAttribute : Attribute
    {
        public string Name { get; }
        public ControlAttribute(string name) => Name = name;
    }


    [AttributeUsage(AttributeTargets.Field)]
    public class IgnoreBindAttribute : Attribute
    {
        public IgnoreBindAttribute() { }
    }


    /// <summary>
    /// Manager of the named controls of a bound view: resolves them by name
    /// and caches the type handlers.
    /// </summary>
    public abstract class ControlsManager : BaseObject
    {
        protected static readonly Dictionary<Type, Type> fHandlerTypes = new Dictionary<Type, Type>();

        private readonly Dictionary<object, IControl> fObjHandlers;
        private readonly Dictionary<string, IControl> fStrHandlers;

        public static void RegisterHandlerType(Type controlType, Type handlerType)
        {
            if (fHandlerTypes.ContainsKey(controlType)) {
                fHandlerTypes.Remove(controlType);
            }
            fHandlerTypes.Add(controlType, handlerType);
        }

        public static void ClearHandlerTypes()
        {
            fHandlerTypes.Clear();
        }

        protected ControlsManager()
        {
            fObjHandlers = new Dictionary<object, IControl>();
            fStrHandlers = new Dictionary<string, IControl>();
        }

        protected override void Dispose(bool disposing)
        {
            if (disposing) {
                fObjHandlers.Clear();
                fStrHandlers.Clear();
            }
            base.Dispose(disposing);
        }

        /// <summary>
        /// Gets a native control instance by its name from the bound view.
        /// </summary>
        protected abstract object ResolveControl(string controlName);

        private static IEnumerable<FieldInfo> GetAllFields(Type type)
        {
            while (type != null && type != typeof(ControlsManager) && type != typeof(object)) {
                var fields = type.GetFields(BindingFlags.Instance | BindingFlags.NonPublic/* | BindingFlags.Public*/ | BindingFlags.DeclaredOnly);

                foreach (var field in fields) {
                    yield return field;
                }

                type = type.BaseType;
            }
        }

        protected void BindControls(bool skipNulls)
        {
            /*
             * Looking ahead: if forms are opened frequently and in large numbers, the result of `GetFields` can be cached
             * in a `static ConcurrentDictionary<Type, FieldInfo[]>` — this will reduce the overhead to the microseconds.
             */
            var fields = GetAllFields(GetType());

            /*
             * In the mobile version, many components are missing or have been replaced.
             */
            foreach (var field in fields) {
                if (!typeof(IControl).IsAssignableFrom(field.FieldType))
                    continue;

                string fieldName = field.Name;

                if (!fieldName.StartsWith("_"))
                    continue;

                var attrName = field.GetCustomAttribute<ControlAttribute>();
                string controlName = attrName?.Name ?? fieldName.TrimStart('_');

                var attrIgnore = field.GetCustomAttribute<IgnoreBindAttribute>();
                var skipIt = (attrIgnore != null) || skipNulls;

                var controlInstance = GetControl(controlName, field.FieldType, skipIt);
                field.SetValue(this, controlInstance);
            }
        }

        #region Handlers

        public IControl GetControlHandler(object control, Type targetType)
        {
            if (control == null)
                throw new ArgumentNullException(nameof(control));
            if (targetType == null)
                throw new ArgumentNullException(nameof(targetType));

            if (targetType.IsInstanceOfType(control))
                return (IControl)control;

            if (!fObjHandlers.TryGetValue(control, out IControl handler)) {
                Type controlType = control.GetType();

                // the control may be a descendant of the registered type (custom page components, etc.)
                Type lookupType = controlType;
                Type handlerType = null;
                while (lookupType != null && handlerType == null) {
                    fHandlerTypes.TryGetValue(lookupType, out handlerType);
                    lookupType = lookupType.BaseType;
                }

                if (handlerType != null) {
                    handler = (IControl)Activator.CreateInstance(handlerType, control);
                    fObjHandlers.Add(control, handler);
                } else {
                    throw new Exception($"Handler type for `{controlType.Name}` not found");
                }
            }

            if (!targetType.IsInstanceOfType(handler))
                throw new InvalidCastException($"Cannot cast handler `{handler.GetType().Name}` to `{targetType.Name}`");

            return handler;
        }

        public IControl GetControl(string controlName, Type targetType, bool skipNulls = false)
        {
            if (targetType == null)
                throw new ArgumentNullException(nameof(targetType));

            if (!fStrHandlers.TryGetValue(controlName, out IControl control)) {
                var ctlObj = ResolveControl(controlName);

                if (ctlObj == null) {
                    if (skipNulls)
                        return null;

                    throw new ArgumentException($"Field `{controlName}` not found");
                }

                control = GetControlHandler(ctlObj, targetType);
                fStrHandlers.Add(controlName, control);
            } else if (!targetType.IsInstanceOfType(control)) {
                throw new InvalidCastException($"Cached control `{controlName}` cannot be cast to `{targetType.Name}`");
            }

            return control;
        }

        public T GetControlHandler<T>(object control) where T : class, IControl
        {
            return (T)GetControlHandler(control, typeof(T));
        }

        public T GetControl<T>(string controlName) where T : class, IControl
        {
            return (T)GetControl(controlName, typeof(T));
        }

        #endregion
    }


    /// <summary>
    ///
    /// </summary>
    public abstract class FormController<TView> : ControlsManager, IViewController where TView : IView
    {
        protected IBaseWindow fBase;
        protected readonly TView fView;


        public IBaseWindow Base
        {
            get { return fBase; }
        }


        protected FormController(TView view) : base()
        {
            fView = view;
        }

        protected override object ResolveControl(string controlName)
        {
            if (fView == null)
                throw new ArgumentException("View is null");

            return fView.GetControl(controlName);
        }

        protected void BindControls()
        {
            BindControls(AppHost.Instance.HasFeatureSupport(Feature.Mobile));
        }

        public virtual void InitView(IBaseWindow baseWin)
        {
            BindControls();
            SetLocale();

            fBase = baseWin;
        }

        public virtual void DoneView()
        {
        }

        public virtual void UpdateView()
        {
            // dummy
        }

        public virtual void SetLocale()
        {
            // dummy
        }

        public virtual void ApplyTheme()
        {
            // dummy
        }

        protected virtual void SetToolTip(string componentName, string toolTip)
        {
            var ctl = fView.GetControl(componentName);
            fView.SetToolTip(ctl, toolTip);
        }
    }
}
