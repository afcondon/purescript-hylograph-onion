// FFI for Demo.LesMis
export const floor = (n) => Math.floor(n);
export const parseFloat = (s) => globalThis.parseFloat(s);
export const isNaN = (n) => Number.isNaN(n);
export const setInnerHTML = (id) => (html) => () => {
  const el = document.getElementById(id);
  if (el) el.innerHTML = html;
};
