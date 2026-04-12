// FFI for Demo.Dom — the only FFI in the demo package.

export const setSvgContent = (id) => (svgMarkup) => () => {
  const el = document.getElementById(id);
  if (el) el.innerHTML = svgMarkup;
};

export const setCellsSvg = (id) => (svgArray) => () => {
  const el = document.getElementById(id);
  if (el) el.innerHTML = svgArray.join('');
};

export const setCode = (id) => (text) => () => {
  const el = document.getElementById(id);
  if (el) el.textContent = text;
};

export const elementExists = (id) => () => !!document.getElementById(id);
